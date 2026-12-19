+++
title = "cabal build- Where does all the time go?"
date = 2026-12-19
[taxonomies]
authors = ["Andreas Klebinger"]
categories = ["GHC"]
tags = ["case-study", "Deep Dives"]
+++

GHC since version 9.8 allows us to create callbacks from JS to Haskell code, which enables us to create full-fledged browser apps.
This article shows how to use the JS backend with foreign component libraries.

<!-- more -->

This post initially appeared on [the Haskell Discourse.](https://discourse.haskell.org/t/cabal-build-where-does-all-the-time-go/15352)

--------------------

You know the problem. Before you gave up on programming yourself you used to
write a program. You typed cabal build. Your computer did something.

You waited, and waited ... and waited. And eventually it was done.

**But where does all that time go?**

This is a rant, blog, discussion and post about where it goes. What people
are doing about it, where improvements might come from. And random other such
things.

## What can we impove

If we zoom out enough there are just three ways to make programs faster.

* Do things faster. Great, hard, not the topic of this rant.
* Do things in parallel. Great, hard, but really interesting!
* Don't do things. The best option, hard, but usually not as interesting.

I won't cover "how to do X faster" much. But we want to look into parallelism
and not doing things.

## Compiling one module

In order to compile any old haskell file GHC will typically need:

* The input file.
* The interface of the imported modules we compile against.
* The code of the module(s) we depend on for template haskell.

With these in hand ghc can start running the might pipeline:

<img src="module-phases.svg" alt="Compiler phases" width=600px>

This shows already some opportunities:

-------

We can produce the interface for a module eagerly. The next module only needs the *interface* it compiles against to start building. So with enough cores it's worth to start the next module before the first one finished, as soon as we can to pipeline parts of the build. Allowing the next module to start building as soon as the interface is fully known.

There is work towards this end here: https://gitlab.haskell.org/ghc/ghc/-/merge_requests/17074 that
would shorten the critical path by the Core2Stg and CodeGen phases towards the
end. It's at the slop stage by I got the idea from staring at the code for six years so I'm confident it will work out!

------

The static and dynamic passes at the end of the pipeline. These don't depend on
each other and could be run in parallel! How silly of GHC.

However we could also remove the static half of the equation there fully, at some
performance cost for static builds using -dynamic-too: https://gitlab.haskell.org/ghc/ghc/-/work_items/27593

Either option should result in similar speedups on a machine with enough cores. Which these
days is most machines.

-----

There are [also ideas](https://gitlab.haskell.org/ghc/ghc/-/work_items/28121) to apply this sort of pipelining to the typechecking phase of
builds. The main idea being that typechecking the next module, only depends on
typechecking the dependecies.

Ideally this means we can further shorten the critical path. Contrasting the
current approach, with just codeGen pipelining, and then tc on top:

```
Today:
Tc sigs -> Tc -> - - - Core2Core - - - > CodeGen -> Tc sigs -> Tc -> - - - Core2Core - - - > CodeGen

CodeGen Pipelining:

Tc sigs -> Tc -> - - - Core2Core - - - x -> CodeGen
                                       |
                                       |-> Tc sigs -> Tc -> - - - Core2Core - - - -> CodeGen

CodeGen + Tc Pipelining:

Tc sigs -> Tc -> - - - Core2Core - - - x -> CodeGen
        |                              |
        -> Tc sigs -> Tc ->         -> x -> - - - Core2Core - - - -> CodeGen
```

Note that how much each phase takes, and therefore how much of a win pipelining is, depends
heavily on your application. For the `attoparsec` example the win from typechecking
would be less than 5%. However for a type heavy application it can be far higher!

## Package dependencies

Cabal builds packages, potentially in parallel. With each package building multiple
modules in parallel when [--semaphore](https://www.well-typed.com/blog/2023/08/reducing-haskell-parallel-build-times/) is being used (or -j passed as ghc option explicitly).

However packages that depend on each other are being built one after another by cabal
invoking `ghc --make` one per package:

<img src="one-make-call.svg" alt="Packages built serially" width=600px>

However Data.MonoTraversable doesn't even depend on anything from vector-algorithms.
So could be compiled in parallel to the rest of vector. That seems like an easy win!

There are basically two ideas to tackle this going around:

* Using [multiple home units](https://well-typed.com/blog/2022/01/multiple-home-units/) to
  let GHC figure out how to compile the packages in parallel and execute this.
* Use `ghc -M` to figure out dependencies across packages. Then have some external
  tool invoke `ghc` one way or another based on the ghc provided information.

The benefit is *generally* comparable. Here is the above but using multiple home units:

<img src="two-make-calls.svg" alt="Packages built intertwined" width=600px>

We don't really do any more work here! We just do it in parallel, and it means we finish about 20% or so earlier.

## Persistent workers, caches and you

Beyond this there is various work going on to *do less*. The main approach there is
doing less through caching. A notoriously easy thing to get right.

-----

More sophisticated tools (e.g. buck, nix) allow companies to set up caches across machines.
Which means only the first of your colleagues to compile vector has to suffer
through it's full build time. Anyone else can reuse these artefacts. Simon M is quite keen on this currently.

The trade off here is mostly that now you have two problems, because you added caching. But I'm sure one (or the LLM of choice I suppose :sweat_smile:) can work out the kinks.

-----

The other kind of caching is a bit different. Remember the mention of "Module interfaces"
from earlier? These are typically written to disk as .hi files. And then loaded by
GHC on demand, decoded and used in their decoded form.

With a so called persistent worker you get an executable that keeps them in process
memory in their decoded form across builds. This means any new compilation will avoid the disk
load, the decoding step, and can re-use them immediately.

Another advantage is that you save the time to launch a new ghc executable for
every package and/or module. In some of my own experiments just getting rid of spawning a new executable sped up building ghc by >10% all by itself without any other caching. However this is mostly due to ghc's hadrian not using ghc --make.

The downsides here are mostly that this depends on the GHC API and can lead to
higher memory use as the data is kept in memory.

-----

Of course these approaches can be combined. Keeping module interfaces in memory
is most impactful when recompiling a package after modifications. While caching
of .o/.hi output is most impactful for full rebuilds. And nothing stops someone
from doing both.

## What does this mean?

I expect many workflows to get a lot faster over the next year!

If you aren't already use --semaphore with a new cabal and ghc-9.14.2 if you can. It already makes a big difference.

The changes I have in the pipeline should speed up cabal builds by 10-30% on average on top of that with high core counts. And it should be applicable to most of the current build server projects.

Parallelizing --dynamic-too should improve that further! Although not by quite as much.

Teaching cabal about fine grained dependencies/multiple home units should add another very large
improvement on top of that. I'm not aware of active work towards this but I'm
optimistic it will be picked up within a year.

There might be wins to be had at [lower levels](https://gitlab.haskell.org/ghc/ghc/-/merge_requests/15650) on top of that. But compared to the above these are slim pickings so are not and should not be the focus right now.

And yes, I'm sure even agents will be able to make good use of most of these
improvements as well ;-)

--------

If you have questions, comments or ideas post them on the [discourse thread!](https://discourse.haskell.org/t/cabal-build-where-does-all-the-time-go/15352)