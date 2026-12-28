---
title: "We have Antithesis at home: testing a Raft implementation in Haskell"
date: 2026-12-22
summary: The Haskell ecosystem now has a fully-featured, generic Raft implementation. How do we evaluate its correctness? With sweat, deterministic simulation testing, and Jepsen!
tags: software engineering, distributed systems
---

*Featured in [Haskell Weekly issue 556](https://haskellweekly.news/issue/556.html)*

I love distributed systems. There's something so fun about solving problems while also being constrained to their limitations. I can't get enough of it!

At the beginning of 2026, I decided to give the Haskell ecosystem its own production-ready implementation of the [Raft consensus algorithm](https://raft.github.io/). The goal was to leverage as much of Haskell's power as possible to ensure a _flexible_, _correct_, and _performant_ implementation. I had no doubt that flexibility and performance would be excellent, but ensuring the _correctness_ of distributed systems is pure nightmare fuel.

In recent years, there have been some strides in that regard. [Antithesis](https://antithesis.com) is a company that offers something magical: deterministic simulation testing of arbitrary, black-box executables. You provide your containers, _unmodified_, and Antithesis' software will explore its state space and inform you of _interesting states_ it can find -- usually bugs. In a way, Antithesis' stack is the ultimate property-based testing setup. This technology's roots come from simulation testing for the distributed database [FoundationDB](https://www.foundationdb.org); testing distributed systems may be _hard_, but it can be done.

Well, I don't have access to Antithesis' tech. But ensuring the correctness of our software is more important than ever. How far can I get in replicating its promises? Farther than you would expect!

In this post, I'll explain the technology and techniques that power the testing behind [`raft-consensus`](https://github.com/LaurentRDC/distributed-consensus), a Haskell package for implementing distributed, fault-tolerant state machines based on the Raft algorithm. Here are a few fun bugs that were uncovered along the way:

* Deterministically simulating the Haskell runtime system demonstrated [a race condition that running for days didn't surface](https://github.com/LaurentRDC/distributed-consensus/commit/340508d964b44b2cb4be8c2906c276ecaae14131);
* Monitors written using linear temporal logic [revealed that I forgot to persist cluster votes to disk](https://github.com/LaurentRDC/distributed-consensus/commit/7a16f620963a151b213a056d08c05a12286f5012), leading to double-votes;
* Simulations showed the [log-catchup backoff strategy was unnecessarily inefficient](https://github.com/LaurentRDC/distributed-consensus/commit/3e428252d233f291797fcccc723c9bb5916fc111), which resulted in rare cases of extremely slow crash recovery;
* Injecting network partitions showed that, [leaders never stepped down](https://github.com/LaurentRDC/distributed-consensus/commit/50cc064e8e7c2da286bb403f8d93e0772acef294), manifested by the existence of multiple cluster leaders;
* [Comparing which peer had the most recent data was subtly broken](https://github.com/LaurentRDC/distributed-consensus/commit/f437af0e434fb1e02ecc024c09cd2ae88e44811c), leading to committed log entries being lost;
* Testing with Jepsen and LazyFS showed that [log entries received _while_ snapshotting could be lost in the case of a crash](https://github.com/LaurentRDC/distributed-consensus/commit/5640a083b967e5ca69d6e7bf9c54f1f152e0468f);

[The title of this post is inspired by this wonderful picture](https://knowyourmeme.com/photos/1479663-we-have-food-at-home), so expect a little bit of jank. We'll see how deterministic simulation testing can be used for Haskell programs specifically, how to write down distributed systems properties using linear temporal logic, an implementation of linearizability-checking, and how [Jepsen](https://jepsen.io) is used to test how all of the pieces fit together. Enjoy!

--------------------------

The Raft consensus algorithm describes how multiple servers in a cluster can coordinate to act as one big, strongly-consistent state machine to clients. At its very core, a Raft server takes a _pure_ function like this:

```haskell
myStateMachine :: input -> state -> (state, output)
```

and distributes it over multiple nodes of a cluster. To do this, cluster nodes elect a leader, which is responsible for processing client requests. Leaders that become unresponsive (e.g. due to a crash) are deposed and the cluster can pick back up where the previous leader left off, giving Raft clusters fault-tolerance.

[The Raft paper is surprisingly readable](https://raft.github.io/raft.pdf), so check it out for the details. What you need to know for this blog post is that a Raft server implementation needs:

* networking, to communicate with peers and with clients;
* concurrency, to increase coordination throughput;
* persistence, to make the state durable and ensure fault-tolerance.

Oof, that's a lot of IO. The fine folks at Antithesis made the galaxy-brain move of building a [hypervisor](https://antithesis.com/blog/deterministic_hypervisor/) to make all of this IO deterministic, but I ain't got time for that. We'll use Haskell to control side-effects at the type-level.

### Deterministic simulation of the Haskell runtime system

At its heart, deterministic simulation testing is about controlling all sources of randomness during testing, including clocks and other IO like networks, but also system-specific things like thread scheduling. Controlling this randomness necessitates the _simulation_ of the platform on which your program runs. The key here is that it's possible to replay a program execution because all of the simulation's randomness can be traced back to a seed value. If you've ever tried to track down an intermittent concurrency bug, you'll know that having a good reproducer is key!

Haskell's type system and purity make controlling randomness straightforward. We can switch away from explicit `IO`, and instead use a type parameter `m`, such that we can run the Raft algorithm both in production (using `m ~ IO`), but also in a pure, deterministic simulation. What would `m` be in this case? [`io-sim` to the rescue!](https://github.com/IntersectMBO/io-sim)

`io-sim`, and its sibling package, [`io-classes`](https://hackage.haskell.org/package/io-classes-1.10.1.0), are libraries which abstract over IO actions to provide support for both `IO`, and for `IOSim`, an environment that deterministically simulates a Haskell runtime system in pure, side-effect-free code. Consider a server handler that increments some internal counter via software transactional memory:

```haskell
import Control.Concurrent.STM (TVar, modifyTVar', atomically) -- from `stm`

handler :: TVar Int -> IO ()
handler counter = atomically (modifyTVar' counter (+1))
```

we write our code abstracting the details of the `IO` effect, to _anything that can run software transactions_:

```haskell
import Control.Concurrent.Class.MonadSTM (TVar, modifyTVar', atomically) -- from `io-classes`

handler :: MonadSTM m => TVar m Int -> m ()
handler counter = atomically (modifyTVar' counter (+1))
```

where `m` _could_ be `IO`. In that case, both versions of `handler` compile to the same thing. But you can also use `m ~ IOSim` in combination with `runSimOrThrow` to have a simulation with no real IO. Here's a slightly more complex example:

```haskell
import Control.Monad.IOSim -- from `io-sim`
import Control.Concurrent.Class.MonadAsync
import Control.Concurrent.Class.MonadSTM

increment, decrement :: MonadSTM m => TVar m Int -> m ()
increment counter = atomically (modifyTVar' counter (+1))
decrement counter = atomically $ do
    v <- readTVar counter

    -- never decrement to a negative number
    when (v > 0) $
        writeTVar counter (v - 1)

simulation :: IOSim s Int
simulation = do
    counter <- newTVarIO 0
    -- Increment and decrement in parallel.
    concurrently
        (replicateM_ 5 (increment counter))
        (replicateM_ 5 (decrement counter))

    atomically (readTVar counter)

test :: Bool
test = let result = runSimOrThrow simulation
        in result == 0
```

Here, you might expect that since we increment 5 times, and decrement 5 times, regardless of concurrency, we should have `result` be 0. But, we made a crucial mistake! Depending on the interleavings of `increment` and `decrement`, we might decrement 5 times from the beginning where `counter` is 0, and then `increment` gets scheduled 5 times, such that the simulation returns `5`. Oops!

To catch this issue, we need to vary the scheduling of threads, to explore _race conditions_. This can be done using `io-sim`'s `exploreSimTrace`:

```haskell
testRaces :: Property
testRaces =
    exploreSimTrace
        id
        (exploreRaces >> simulation)
        (\_ trace -> case trace of
            Nil (MainReturn result) -> result == 0
            ... -- left as exercise
        )
```

where the `Property` type comes from [`QuickCheck`](https://hackage.haskell.org/package/QuickCheck), the legendary library that introduced the concept of property-based testing. Running `testRaces` using `quickCheck` will explore thread interleavings, which will no doubt reveal the problem with our STM-based program![^correct]

[^correct]: For your information, the correct program would have had:

    ```haskell
    decrement counter = atomically $ do
        v <- readTVar counter

        check (v > 0) -- new: retry until v > 0
        writeTVar counter (v - 1)
    ```

`exploreSimTrace` is even cooler than it appears: it uses [partial-order reduction](https://hackage-content.haskell.org/package/io-sim-1.9.1.0/docs/Control-Monad-IOSim.html#g:4) to *systematically* and *efficiently* explore our program's state space. It's not just a random walk.

I've thrown a lot at you so far. The gist is that it's possible to simulate the Haskell runtime system with `io-sim` to catch concurrency bugs, and deterministically replay the situations that expose those bugs. The price of this lighter-weight approach, compared to Antithesis's hypervisor, is that you need to rewrite your Haskell software to be based on `io-classes`. On the positive side, using `io-sim` buys the ability to iterate very quickly, locally, and for free.

### Testing infrastructure

Without going into the implementation details, we have a function for a Raft server which morally looks like

```haskell
runRaftServer
    :: (MonadAsync m, MonadSTM m, ...)
    => Config          -- ^ Runtime configuration
    -> Implementation  -- ^ Details of how networking and persistence are implemented
    -> m ()
```

Here, the `m` type parameter is an abstract Monad, and the typeclass constraints require that this `m` have access to `async` capabilities, `stm` capabilities, etc. In production, it'll be `IO`, or something based on `IO`, but for testing, `m` will be `IOSim`, as per the previous section. The question is: how can we test this?

The short answer is a hierarchy of threads for each server and client, as well as a simulated networking fabric, such that we can inject faults into the simulation (e.g. crashes and network partitions). The longer answer is that we want a few things:

* Generate initial conditions using QuickCheck (e.g. how many nodes, how many clients, when should the server membership change, etc.);
* Set up an infrastructure such as a network fabric;
* Spawn clients and servers in separate threads;
* Let simulated clients drive the test by generating requests and tracing them;
* As the servers are responding to requests and coordinating, inject faults on a deterministic, pseudo-random schedule;

In particular, the key insight is that since `exploreSimTrace` is deterministic, we want to generate random configurations outside of it (with QuickCheck), and run the test infrastructure **inside the simulation**. This makes everything deterministic, given QuickCheck's seed value. [You can read the implementation here](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Test/Distributed/Consensus/Raft.hs), although some things will only make sense once you have read through this entire post.

I'll make one observation here, which is that the simulation is only as good as the faults being injected, so let's talk about faults. The `raft-consensus` test suite uses the [`random`](https://hackage.haskell.org/package/random) package's pseudo-random pure number generators to determine when a fault should kick in. The most interesting fault that I've simulated is *network partitioning*. The Raft algorithm should gracefully handle the case where a network splits, in which case cluster nodes may not be able to contact some of their peers. In `raft-consensus`, this is done by generating a [random graph](https://github.com/LaurentRDC/distributed-consensus/blob/master/raft-consensus/tests/Test/Distributed/Consensus/Raft.hs#L1025-L1050) to describe which nodes can talk to which peers; messages that don't follow these constraints are simply dropped.

Some faults are harder to simulate, such as zeroing the disk cache in the event of a power-loss-like event, which would surface issues with persisting information to disk. The last section of this blog post will touch on this!

### Observing interesting states with tracing

With our testing infrastructure, we can simulate a Raft cluster and clients actions. So, how do we know it works? If we can explore the system's states, how can we tell what a bad state looks like?

There are two components to this. The first is tracking information about where we are in the state-space while the Raft cluster is executing. The second is being able to express what makes a state "interesting".

On tracking information, this is relatively straightforward. We first define a datatype that contains all interesting observations from our system:

```haskell
type TraceContext = ... -- metadata

data RaftEvent
    = LeaderElected TraceContext
    | ElectionTriggered TraceContext
    | ...
    | LogEntryApplied TraceContext ...
```

[The real implementation shows many more interesting observations](https://github.com/LaurentRDC/distributed-consensus/blob/77ce7a94380ca6b341d1a556cca11468c31bf66e/raft-consensus/src/Distributed/Consensus/Raft/Implementation.hs#L383), but you get the gist. Then, at various places in the algorithm execution, we can use `io-sim`'s [`traceM`](https://hackage-content.haskell.org/package/io-sim-1.9.1.0/docs/Control-Monad-IOSim.html#v:traceM) to, well, trace the execution of our program. Then, we can update our simulation test with a check that the trace _makes sense_, which we'll discuss a bit further:

```haskell
import Test.QuickCheck (conjoin)

-- Check that all expected properties hold
checkTrace :: [RaftEvent] -> Property
checkTrace trace =
    conjoin [ checkProperty1 trace
            , checkProperty2 trace
            , ...
            , checkPropertyN trace
            ]
```

Cool, so `io-sim` has all of the machinery needed to trace our system's evolution according to our expectations. Expressing our expectations is the next step.

### Expressing what's right and wrong

The Raft paper expresses some properties that always hold for a cluster. One example is that the history of a Raft cluster is broken down in _terms_, during which there can be at most one leader. The idea is that when an election is triggered, a candidate node's term is incremented by one, and the election starts. Either the election results in a leader, or the election fails (e.g. everyone votes for themselves at the same time), which leads to another election trigger that increments the term yet again.

Expressing this property is easy enough, by keeping track of each term for which we've seen a leader. If we get a leader elected in a term we've seen, the property has failed:

```haskell
import qualified Data.Set as Set

atMostOneLeaderPerTermProperty :: [RaftEvent] -> Property
atMostOneLeaderPerTermProperty events = go Set.empty events
  where
    go :: Set Term -- ^ Terms for which a leader is known
       -> [RaftEvent]
       -> Property
    go seenTermsWithLeaders [] = pure ()
    go seenTermsWithLeaders (LeaderElected context : rest) = do
        assert
            "Expecting at most one leader per term"
            (context.term `Set.notMember` seenTermsWithLeaders)
        go (Set.insert context.term seenTermsWithLeaders) rest
    go seenTermsWithLeaders (_ : rest) = go seenTermsWithLeaders rest
```

That works, but it's a bit hard to parse visually. It also means that implementing a new property requires quite a bit of thinking. There had to be a better way.

The answer, as I learned seeing [how `io-sim` is used in the wild](https://github.com/IntersectMBO/ouroboros-network/blob/1eabe1307ae8cc1df4139c030b5a59981f64e575/ouroboros-network/tests-lib/lib/Test/Ouroboros/Network/Data/Signal.hs), is called [_linear temporal logic_](https://en.wikipedia.org/wiki/Linear_temporal_logic) (fair warning: I find the Wikipedia article rather opaque). The idea is simple in principle. A property of a temporal trace is a function `[RaftEvent] -> Bool`; it either fails or it succeeds. Linear temporal logic describes building blocks for expressing such a property. Here are a few examples of building blocks:

* `never :: (RaftEvent -> Bool) -> [RaftEvent] -> Bool` ensures that a function never returns `True`;
* `eventually :: (RaftEvent -> Bool) -> [RaftEvent] -> Bool` checks that a function will return `True` _at least once before_ the trace ends;

The most versatile building block is `whenever`:

```haskell
whenever ::
    (RaftEvent -> Maybe a) ->     -- ^ Trigger
    (a -> [RaftEvent] -> Bool) -> -- ^ property to check starting after the trigger
    [RaftEvent] -> Bool
```

Using these building blocks, we _could_ rewrite our `atMostOneLeaderPerTermProperty` to:

```haskell
-- reusable helper
electionInTerm :: RaftEvent -> Maybe Term
electionInTerm (LeaderElected context) = Just context.term
electionInTerm _ = Nothing

atMostOneLeaderPerTermProperty :: [RaftEvent] -> Property
atMostOneLeaderPerTermProperty =
  assert
    $ whenever electionInTerm
    $ \term -> never (duplicateElectionInTerm term)
  where
    duplicateElectionInTerm :: Term -> RaftEvent -> Bool
    duplicateElectionInTerm term ev = electionInTerm ev == Just term
```

This is much nicer to read! The property is easier to understand and debug.

There are many flavours of linear temporal logic. Is the list of events finite or infinite? Is there a monadic interface or not? Packages on Hackage that implement some form of linear temporal logic (e.g. [`simple-ltl`](https://hackage.haskell.org/package/simple-ltl), [`dunai-test`](https://hackage.haskell.org/package/dunai-test), or [`yampa-test`](https://hackage.haskell.org/package/yampa-test)) all do it in slightly different ways for slightly different purposes. For deterministic simulation testing of a concrete Raft implementation, we need linear temporal logic for _finite_ traces, where predicates are slightly richer than `RaftEvent -> Bool` (since we want to change predicates and report errors with precision). This unfortunately meant that I needed to implement it!

### Linear temporal logic for finite traces

The implementation of linear temporal logic for finite traces is anchored on the following datatypes:

```haskell
data Reason e = ... -- Context for errors and failures

data Monitor e a
  = Done !a
  | Fail !(NonEmpty (Reason e))
  | Step
      -- | What to do on end-of-input
      !(Either (NonEmpty (Reason e)) a)
      -- | How to continue
      !(e -> Monitor e a)
  deriving (Functor)
```

and a runner:

```haskell
runMonitor :: Monitor e a -> [e] -> Either (NonEmpty (Reason e)) a
```

[You can view all of the combinators here](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Control/Monitor.hs). It's worth noting one cool twist to linear temporal logic here. Other implementations are basically `[e] -> Bool`, whereas the one I have gone with has a type such that a value can be returned. Specifically, in other implementations, `eventually` would have type `eventually :: (e -> Bool) -> Monitor e Bool`. Why the type parameter?

It's because we want an `Applicative` instance for `Monitor`, to combine multiple `Monitor`s into one that traverses the trace only once.  [You can see the implementation here](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Control/Monitor.hs#L326-L337), and this gives us this function for free:

```haskell
allOf :: [Monitor e a] -> Monitor e [a]
allOf = sequenceA
```

[Then, we can collect all of our properties, and check them by traversing the history of events once](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Test/Distributed/Consensus/Raft/Properties.hs#L98):

```haskell
checkTrace :: [RaftEvent] -> Property
checkTrace = property
           . runMonitor
           ( allOf
             [ property1
             , property2
             , property3
             , ...
             ]
           )
```

This design has been key in being able to set up a [nightly testing run for `raft-consensus`](https://github.com/LaurentRDC/distributed-consensus/commit/ca3517aaa5720adfc1e6a48d6fbaaccddb2f82c0) which simulates ~12 hours of cluster execution in an hour of wall-time, as well as shorter runs on every commit.

### Linearizability of client interactions

The previous sections were about ensuring that the individual servers inside of a Raft cluster behave appropriately, and respect the properties as described in the [Raft paper](https://raft.github.io/raft.pdf). But there's another side to the story: what _should clients see_? That's also specified in the Raft paper: clients should see the results of their requests, as a whole, as if they had happened instantly, exactly once, and between the arrival of the appropriate request and appropriate response. This property is called [**linearizability**](https://jepsen.io/consistency/models/linearizable)[^hw], the strongest form of single-object consistency there is.

[^hw]: M. P. Herlihy and J. M. Wing, *Linearizability: a correctness condition for concurrent objects*, ACM Transactions on Programming Languages and Systems. Volume **12**, issue 3, pages 463 - 492.

In practice, checking that our system is linearizable requires checking that the history of all clients' requests and responses appear to have been executed as part of one history. Well, what do you know, there's no off-the-shelf linearizability-checker in the Haskell ecosystem that I could find. So let's see how one can be made!

The first thing we need is a model of what our cluster is doing. Thankfully, Raft is for state machines, and `raft-consensus`'s state machine is pure as enforced by the type system, so it's rather easy to encode:

```haskell
-- Measured from one of the 'RaftEvent'
data Event timestamp operation
  = Event
  { requested    :: timestamp,
    acknowledged :: timestamp,
    operation    :: operation
  } deriving (Eq, Ord)

data Model state operation
  = Model
  { initialState :: state,
    apply        :: operation -> state -> Maybe state
  }
```

Here, `timestamp` represents some form of timestamping (e.g. nanoseconds since the Epoch), `operation` represents the operations that can be performed on the state (e.g. `Get` and `Put` for a key-value store), and `state` represents the internal state of the state machine (e.g. for a key-value store, `Map key value`). The state's `apply` function should return `Nothing` in case of a violation (e.g. `Get` on a key that is expected to exist, but whose response is empty).

The purpose of linearizability is to determine whether a per-client list of `Event`s respect a given `Model`'s expectations in a linear history. In other words, we want a function `linearizable` such that:

```haskell
linearizable ::
    Model state operation ->
    -- | Per-client history, where a client is uniquely represented by a 'node'
    [(node, Event timestamp operation)] ->
    Bool
```

The main issue here is that since `Event`s happen over an interval of time (from `requested` to `acknowledged`), there could be a lot of candidate linearizations to consider. Brute-force is out-of-the-question, but even if this linearizability-check is implemented efficiently, it's ultimately an NP-complete problem. After a few attempts, I ended up going with depth-first search on the possibilities, following an [explaination by Guanzhou Hu](https://www.josehu.com/technical/2024/07/28/on-line-linearizability-checker.html). You can check out the [implementation here](https://github.com/LaurentRDC/distributed-consensus/blob/master/linearizable/src/Control/Concurrent/Linearizable.hs#L134-L160). See, sometimes practicing leetcode does pay off!

Then, in addition to the cluster properties expressed using linear temporal logic, [we can also check for the linearizability of client request/responses](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Test/Distributed/Consensus/Raft/Client.hs#L23-L35).

This linearizability-checker has been packaged separately for the community as [`linearizable`](https://hackage.haskell.org/package/linearizable). Check it out!

### Testing with Jepsen

One of my favourite quotes is:

> In theory, theory and practice are the same. In practice, they are not.

This blog post has shown you lots of _simulations_ to test `raft-consensus` for correctness. It wouldn't hurt to cross-check that the simulations based on `io-sim` actually represent the way the Haskell runtime system works in IO. There's also a whole class of bugs that live in the interface between the pure Raft logic, and the details of actually doing IO.

The architecture of the project has a core (`raft-consensus`), with concrete adapters for persistence (e.g. `raft-consensus-wal` for persisting information to a write-ahead log) and networking (e.g. `raft-consensus-grapesy` for gRPC networking via the Haskell package `grapesy`). There can be bugs in the way these adapters are implemented, or in a "rubber-meets-the-road" situation where a fault isn't simulated, which is the case for disk-write failures.

Enter [Jepsen](https://github.com/jepsen-io/jepsen), a framework for distributed systems testing via fault injection in real executables. This is more thorough than the deterministic simulation test suite I described above -- for example, it can inject clock skew between cluster nodes -- at the cost of determinism. Therefore, I consider Jepsen testing to be complementary to the other forms of testing described here.

[The test that's implemented in the project](https://github.com/LaurentRDC/distributed-consensus/tree/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing) sets up a simple key-value store using `raft-consensus` and various other parts such as a [write-ahead log implemented as part of this project as well](https://github.com/LaurentRDC/distributed-consensus/tree/f2c8c59ad4289c603c65adc84499a0423bcecff3/wal), and networking between cluster nodes via [Cloud Haskell's `distributed-process` package](https://hackage.haskell.org/package/distributed-process). This key-value store implementation isn't simulated; it is running in `IO`.
The key-value store implements three operations; read, write, and compare-and-swap. Five instances of the key-value store are spun up using Docker Compose, as well as a [Jepsen control node](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing/Dockerfile.control). The Jepsen control node then connects to the cluster via TCP to make requests, and to individual nodes via SSH to inject faults such as crashes (literally `kill -9 <pid>`).

One of the cool things about the Jepsen test here is that it uses [LazyFS](https://github.com/dsrhaslab/lazyfs), a filesystem which can be used to simulate data loss, which is typically hard to simulate using Docker as far as I understand. Then, [Jepsen can have our key-value store nodes mount LazyFS](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing/jepsen/src/raft_register/core.clj#L49). The combination of Jepsen and LazyFS has revealed some extra bugs, which is nice!

Jepsen then [checks that the client interactions are representative of linearizability](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing/jepsen/src/raft_register/core.clj#L273), even in the presence of faults. This counts as a double-check on my homegrown linearizability checker, which is extra nice.

--------------------------

### Conclusion

These are all of the techniques that are used to ensure my implementation of Raft, `raft-consensus`, and its auxiliary libraries, are thoroughly tested. My goal of strengthening the Haskell ecosystem for distributed systems has been achieved; not only does the community have a [generic Raft implementation](https://hackage.haskell.org/package/raft-consensus), but from this effort was also born a high-performance implementation of [concurrent write-ahead logs](https://hackage.haskell.org/package/wal), and of course a [linearizability-checker](https://hackage.haskell.org/package/linearizable).

It's worth nothing what this is _not_. Testing finds bugs, but doesn't ensure the _absence_ of bugs. That's true of the testing techniques used in `raft-consensus`, but also of approaches like Antithesis' hypervisor. Ultimately, the fight for correctness never ends.

Having the testing capabilities described herein has allowed me to focus my efforts recently on _performance_. After setting up a re-implementation of [Etcd's core functionality using `raft-consensus`](https://github.com/LaurentRDC/distributed-consensus/tree/f2c8c59ad4289c603c65adc84499a0423bcecff3/throughput-benchmark), low-hanging fruits were tackled such that `raft-consensus` running in IO -- not in simulations -- has throughput similar to [Etcd](https://etcd.io/), a robust key-value store that also uses the Raft algorithm, for the same exact workload. The test suite guards against correctness regressions that sometime come from performance improvements.

Excited by what you've just read? Let's collaborate! Check out the [`distributed-consensus` project](https://github.com/LaurentRDC/distributed-consensus), and let's make Haskell an excellent choice for the implementation of distributed systems.

<!-- The following HTML cannot be indented, otherwise the Markdown parser considers it a code block -->
<div class="columns is-centered">
<div class="column is-half">
<a href="https://github.com/LaurentRDC/distributed-consensus">
<figure class="image">
<img src="https://github-stats-extended.vercel.app/api/pin/?username=LaurentRDC&repo=distributed-consensus">
</figure>
</a>
</div>
</div>
