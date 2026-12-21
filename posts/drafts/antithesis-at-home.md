---
title: "Draft: We have Antithesis at home"
date: 2026-12-20
summary:
tags: software engineering
---

I love distributed systems. There's something so fun about solving problems while also being constrained to their limitations. I can't get enough of it!

Unfortunately, writing distributed systems in Haskell is harder than it should be, and for a very specific reason: the ecosystem is lacking a little bit. A great example of this is the [Cloud Haskell project](https://github.com/haskell-distributed/distributed-process): the fundamental ideas behind it are interesting, what's there works well, but some relatively basic things, like automated node discovery, are missing.

At the beginning of 2026, I decided to tackle this issue head on, by giving the Haskell ecosystem its own implementation of the [Raft consensus algorithm](https://raft.github.io/). The goal was to leverage as much of Haskell's power as possible to ensure a _flexible_, _correct_, and _performant_ implementation. I had no doubt that flexibility and performance would be excellent, but ensuring the _correctness_ of distributed systems is pure nightmare fuel.

Well, in recent years, there's been some strides in that regard. [Antithesis](https://antithesis.com) is a company that offers something magical: deterministic simulation testing of arbitrary, black-box executables. You provide your containers, _unmodified_, and Antithesis' software will explore its state space and inform you of _interesting states_ it can find -- usually bugs. In a way, Antithesis' stack is the ultimate property-based testing setup. Antithesis' technological roots come from pioneering deterministic simulation testing the distributed database [FoundationDB](https://www.foundationdb.org). So testing distributed systems is at least possible!

Well, I don't have access to Antithesis' tech. But ensuring the correctness of our software is more important than ever. How far can I get in replicating its promises?

[The title of this post is inspired by this wonderful picture](https://knowyourmeme.com/photos/1479663-we-have-food-at-home)

In this post, I'll explain the technology that powers the testing behind [`raft-consensus`](https://github.com/LaurentRDC/distributed-consensus), a Haskell package for implementing distributed, fault-tolerant state machines based on the Raft algorithm. Prepare to see deterministic simulation testing, but also, linear temporal logic, linearizability-checking, and a little surprise at the end.

--------------------------

Let's start with the very basics: the Raft consensus algorithm describes how multiple servers in a cluster can coordinate to act as one big, strongly-consistent state machine to clients. At it's very core, a Raft server takes a _pure_ function like this:

```haskell
myStateMachine :: input -> state -> (state, output)
```

and distributes it over multiple nodes of a cluster. The process by which this replication is done loosely looks like this:

```haskell
main = forever $ do
    -- Client-driven interaction
    request <- awaitClientRequest

    -- Coordinate with peers in the cluster to ensure the request is known
    -- by all peers
    forConcurrently peers (\peer -> coordinateWithPeer peer request)

    -- Persist the request into a log, from which the state could be derived in case
    -- of a failure (e.g. power loss)
    writeDown request

    -- Request then gets applied to the state machine
    output <- applyToStateMachine request

    -- Respond to the client with the result of the state machine output
    respondTo request.client output
```

I'm hiding all of the gnarly details of what's going on, to tell you that a Raft server needs:

* networking, to communicate with peers and with clients;
* concurrency, to increase coordination throughput;
* persistence, to make the state durable and ensure fault-tolerance.

Oof, that's a lot of IO. The fine folks at Antithesis made the galaxy-brain move of building a [hypervisor](https://antithesis.com/blog/deterministic_hypervisor/) to make all of this IO deterministic, but I ain't got time for that, so I'll take a shortcut. We'll use Haskell to control side-effects at the type-level.

### Deterministic simulation of the Haskell runtime system

In Haskell's type system, we can switch away from explicit `IO`, and instead use a type parameter `m`, such that we can run the Raft algorithm both in production (using `m ~ IO`), but also in a pure, deterministic simulation. What would `m` be in this case? [`io-sim` to the rescue!](https://github.com/IntersectMBO/io-sim)

`io-sim`, and its sibling package, [`io-classes`](https://hackage.haskell.org/package/io-classes-1.10.1.0), are libraries which abstract over IO actions to provide support for both `IO`, and for `IOSim`, an environment that deterministically simulates a Haskell runtime system in pure, side-effect-free code. Consider a server handler that increments some internal counter via software transactional memory:

```haskell
import Control.Concurrent.STM -- from `stm`

handler :: TVar Int -> IO ()
handler counter = atomically (modifyTVar' counter (+1))
```

we write our code abstracting the details of the `IO` effect, to _anything that can run software transactions_:

```haskell
import Control.Concurrent.Class.MonadSTM -- from `io-classes`

handler :: MonadSTM m => TVar m Int -> m ()
handler counter = atomically (modifyTVar' counter (+1))
```

where `m` _could_ be `IO`. In that case, both versions of `handler` compile to the same thing. But you can also use `m ~ IOSim` in combination with `runSim` to have a simulation with no real IO:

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
        (replicateM 5 (increment counter))
        (replicateM 5 (decrement counter))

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
            -- other traces indicate exceptions or irrelevant states
            _ -> False
        )
```

where the `Property` type comes from [`QuickCheck`](https://hackage.haskell.org/package/QuickCheck), the legendary library that introduced the concept of property-based testing. Running `testRaces` using `quickCheck` will explore various thread interleavings, which will no doubt reveal the problem with our STM-based program!

For your information: the correct program would have had:

```haskell
decrement counter = atomically $ do
    v <- readTVar counter

    check (v > 0) -- new: retry until v > 0
    writeTVar counter (v - 1)
```

I've thrown a lot at you so far. I'm sorry if this is too much -- the details aren't interesting to everyone. The gist is that it's possible to simulate the Haskell runtime system with `io-sim` to catch concurrency bugs, at the cost of rewriting your software using `io-classes`. To implement a tricky algorithm like Raft, I'm happy to pay that price, though!

### Testing infrastructure

Without going into the implementation details, we have a function for a Raft server which morally looks like

```haskell
runRaftServer
    :: (MonadAsync m, MonadSTM m, ...)
    => Config          -- ^ Runtime configuration
    -> Implementation  -- ^ Details of how networking and persistence are implemented
    -> m ()
```

Here, the `m` type parameter is an abstract Monad, and the typeclass constraints require that this `m` have access to `async` capabilities, `stm` capabilities, etc. It could be `IO` in production, but for testing, `m` will be `forall s. IOSim s`, as per the previous section. The question is: how can we test this?

The short answer is a hierarchy of threads for each server and client, as well as a simulated networking fabric, such that we can inject faults into the simulation (e.g. crashes and network partitions).

The longer answer is that we want a few things:

* Generate initial conditions using QuickCheck's `Gen` facilities;
* Set up a infrastructure such as a network fabric;
* Spawn clients and servers in separate threads;
* Let simulated clients drive the test by generating requests and tracing them;
* As the servers are responding to requests and coordinating, inject faults on a deterministic, pseudo-random schedule;

In particular, the key insight is that since `exploreSimTrace` is deterministic, we want to generate random configurations outside of it (in QuickCheck's `Gen` monad), and run the test infrastructure **inside the simulation**. This makes everything deterministic, although the initial conditions are randomized by QuickCheck.

Most of the details aren't particularly interesting. [You can read the implementation here](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Test/Distributed/Consensus/Raft.hs), although some things will only make sense once you have read through this entire post. I'll make one observation here, which is that the simulation is only as good as the faults being injected, so let's talk about faults.

The `raft-consensus` test suite uses the [`random`](https://hackage.haskell.org/package/random) package's pseudo-random pure number generators to determine when a fault should kick in. Given a probability that a fault should happen (e.g. 1%), the [geometric distribution](https://en.wikipedia.org/wiki/Geometric_distribution) is used to determine how much time should the fault injector process wait before injecting the fault.

The most interesting fault that I've simulated is *network partitioning*. The Raft algorithm should gracefully handle the case where a network splits, in which case cluster nodes may not be able to contact some of their peers. In `raft-consensus`, this is done by generating a [random graph](https://github.com/LaurentRDC/distributed-consensus/blob/master/raft-consensus/tests/Test/Distributed/Consensus/Raft.hs#L1025-L1050) to describe which nodes can talk to which peers; messages that don't follow these constraints are simply dropped.

Some faults are harder to simulate, such as zeroing the disk cache in the event of a power-loss-like event, which would surface issues with persisting information to disk. The last section of this blog post will touch on this!

### Observing interesting states with tracing

With our testing infrastructure, we can simulate a Raft cluster and clients actions. So, how do we know it works? If we can explore all of the system's states, how can we tell if there are bad states out there?

There's two components to this. The first is tracking information about where we are in the state-space while the Raft cluster is executing. The second is being able to express what makes a state "interesting".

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
import QuickCheck (conjoin)

-- Check that all expected properties hold
checkTrace :: [RaftEvent] -> Property
checkTrace trace =
    conjoin [ checkProperty1 trace
            , checkProperty2 trace
            , ...
            , checkPropertyN trace
            ]
```

Cool, so `io-sim` has all of the machinery needed to ensure that our system evolves according to our expectations. Expressing our expectations is the next step.

### Expressing what's right and wrong

The Raft paper expresses some properties that always hold for a cluster. One example is that the history of a Raft cluster is broken down in _terms_, during which there can be at most one leader. The idea is that when a leader election is triggered, all cluster nodes' terms are incremented by one, and the election start. Either the election results in a leader, or the election fails (e.g. everyone votes for themselves at the same time), which leads to another election trigger that increments the term yet again.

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
        go (Set.insert context.term seenTermsWithLeaders rest)
    go seenTermsWithLeaders (_ : rest) = go seenTermsWithLeaders rest
```

That works, but it's a bit hard to parse visually. It also means that implementing a new property requires quite a bit of thinking. There had to be a better way.

The answer, as I learned seeing [how `io-sim` is used in the wild](https://github.com/IntersectMBO/ouroboros-network/blob/1eabe1307ae8cc1df4139c030b5a59981f64e575/ouroboros-network/tests-lib/lib/Test/Ouroboros/Network/Data/Signal.hs), is called [_linear temporal logic_](https://en.wikipedia.org/wiki/Linear_temporal_logic) (fair warning: I find the Wikipedia article rather opaque). The idea is simple in principle. A property of a temporal trace is a function `[RaftEvent] -> Bool`; it either fails or it succeeds. Linear temporal logic describes building blocks for expressing such a property. Here's a few examples of building blocks:

* `never :: (RaftEvent -> Bool) -> [RaftEvent] -> Bool` ensures that a function never returns `True`;
* `eventually :: (RaftEvent -> Bool) -> [RaftEvent] -> Bool` checks that a function will return `True` _at least once before_ the trace ends;

The most versatile building block is `whenever`:

```haskell
whenever ::
    (RaftEvent -> Maybe a)     -- ^ Trigger
    (a -> [RaftEvent] -> Bool) -- ^ property to check starting after the trigger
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

The issue with linear temporal logic is that there's many flavours of this. Is the list of events finite or infinite? Is there a monadic interface or not? Packages on Hackage that implement some form of linear temporal logic (e.g. [`simple-ltl`](https://hackage.haskell.org/package/simple-ltl), [`dunai-test`](https://hackage.haskell.org/package/dunai-test), or [`yampa-test`](https://hackage.haskell.org/package/yampa-test)) all do it in slightly different ways for slightly different purposes. For deterministic simulation testing of a concrete Raft implementation, we need linear temporal logic for _finite_ traces, where predicates are slightly richer than `RaftEvent -> Bool` (since we want to change predicates and report errors with precision). This unfortunately meant that I needed to implement it!

### Linear temporal logic for finite traces

This could deserve its own blogpost, but I'll be quick: the implementation is anchored on the following datatypes:

```haskell
data Reason e = ... -- Context for exceptions

type Reasons e = NonEmpty (Reason e)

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
runMonitor :: Monitor e a -> [e] -> Either (Reasons e) a
```

Using this structure, we can write `eventually` like so:

```haskell
eventually :: (e -> Maybe a) -> Monitor e a
eventually f = go
  where
     go =
       Step
         (Left unexpectedEnd) -- The trace must not end until `f` is true at least once!
         (\e -> case f e of
           Nothing -> go      -- predicate hasn't passed yet; we recur
           Just x  -> Done x  -- monitor has completed!
         )
```

I'll spare you the other combinators, but [you can view them here](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Control/Monitor.hs).

It's worth noting one cool twist to linear temporal logic here. Note that other implementations are basically `[e] -> Bool`, whereas the one I have gone with has a type such that a value can be returned. Specifically, in other implementations, `eventually` would have type `eventually :: (e -> Bool) -> Monitor e Bool`. Why the type parameter?

The answer has to do with the ability to evaluate two linear temporal logic formulae at the same time. With a type parameter, one can write an `Applicative` instance for `Monitor e a` that allows to run two `Monitor`s in paralle, by which I mean they can independently succeed or fail while traversing the list of events once:

```haskell
instance Applicative (Monitor e) where
  p <*> q = go p q
    where
      -- Monitors still running: feed one event to both monitors at once
      go (Step ef kf) (Step ea ka) =
        Step (ef <*> ea) (\e -> go (kf e) (ka e))
      -- rest left as exercise
```

This is very cool because it allows to write the combinator `both`:

```haskell
-- | Succeeds if both branches succeed
both ::
  Monitor e a ->
  Monitor e b ->
  Monitor e (a, b)
both = liftA2 (,)
```

Depending on your level of experience with Haskell, this may look underwhelming, but it's certainly _useful_ when the input `[RaftEvent]` is tens of millions of events long. Then, the implementation of `checkTrace` above, that uses `QuickCheck.conjoin`, becomes much more efficient using a new `allOf` combinator, which is basically `both` over a list:

```haskell
allOf :: [Monitor e a] -> Monitor e [a]
allOf = sequenceA
```

[Then, we can collect all of our properties, and check them by traversing the history of events once](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Test/Distributed/Consensus/Raft/Properties.hs#L98).

### Strict serializability of client interactions

The previous sections were about ensuring that the individual servers inside of a Raft cluster behave appropriately, and respect the properties as described in the [Raft paper](https://raft.github.io/raft.pdf). But there's another side to the story: what _should clients see_? That's also specified in the Raft paper: clients should see the results of their requests, as a whole, as if they had happened instantly, exactly once, and between the arrival of the appropriate request and appropriat resppponse. This property is called [**strict serializability**](https://jepsen.io/consistency/models/strong-serializable), the strongest form of consistency there is.

In practice, ensuring that our system is strict-serializable *in practice* requires checking that the history of all clients' requests and responses appear to have been executed as part of one history, a check called **linearizability**. Well, what do you know, there's no off-the-shelf linearizability-checker in the Haskell ecosystem that I could find. So let's see how one can be made!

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

Here, `timestamp` represents some form of timestamping, but the details of the type don't really matter as long as things can be put in order. `operation` represents the operations that can be performed on the state (e.g. `Get` and `Put` for a key-value store), and `state` represents the internal state of the state machine (e.g. for a key-value store, `Map key value`). The state's `apply` function should return `Nothing` in case of a violation (e.g. `Get` on a key that is expected to exist, but whose response is empty).

 The purpose of linearizability is to determine whether a per-client list of `Event`s respect a given `Model`'s expectations in a linear history. In other words, we want a function `linearizable` such that:

```haskell
linearizable ::
    Model state operation ->
    -- | Per-client history, where a client is uniquely represented by a 'node'
    [(node, Event timestamp operation)] ->
    Bool
```

The main issue here is that since `Event`'s happen over an interval of time (from `requested` to `acknowledged`), there could be a lot of candidate linearizations to consider. Brute-force is out-of-the-question, but even if this linearizability-check is implemented efficiently, we'll never be able to handle more than a few thousand events.

After a few attempts, I ended up going with depth-first search on the possibilities. This blog post is already getting pretty long, so you can check out the [implementation here](https://github.com/LaurentRDC/distributed-consensus/blob/master/linearizable/src/Control/Concurrent/Linearizable.hs#L134-L160). See, sometimes practicing leetcode does pay off!

Then, in addition to the cluster properties expressed using linear temporal logic, [we can also check for the linearizability of client request/responses](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/raft-consensus/tests/Test/Distributed/Consensus/Raft/Client.hs#L23-L35).

This linearizability-checker has been packaged separately for the community as [`linearizable`](https://hackage.haskell.org/package/linearizable). Check it out!

### Here's your surprise: testing with Jepsen

This blog post has shown you everything I've done in Haskell to test `raft-consensus` for correctness, including simulated faults. But, there's also a whole class of bugs that live in the interface between the pure Raft logic, and the details of actually doing IO.

The architecture of the project has a core (`raft-consensus`), with concrete adapters for persistence (e.g. `raft-consensus-wal` for persisting information to a write-ahead log) and networking (e.g. `raft-consensus-grapesy` for gRPC networking via the Haskell package `grapesy`). There can be bugs in the way these adapters are implemented, or in a "rubber-meets-the-road" situation where a fault isn't simulated, which is the case for disk-write failures.

Enter [Jepsen](https://github.com/jepsen-io/jepsen), a framework for distributed systems testing via fault injection in real executables. This is more thorough than the deterministic simulation test suite I described above -- for example, it can inject clock skew between cluster nodes -- at the cost of determinism. Therefore, I consider Jepsen testing to be complementary to the other forms of testing described here.

[The test that's implemented in the project](https://github.com/LaurentRDC/distributed-consensus/tree/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing) sets up a simple key-value store using `raft-consensus` and various other parts such as a [write-ahead log implemented as part of this project as well](https://github.com/LaurentRDC/distributed-consensus/tree/f2c8c59ad4289c603c65adc84499a0423bcecff3/wal), and networking between cluster nodes via [Cloud Haskell's `distributed-process` package](https://hackage.haskell.org/package/distributed-process). The key-value store implements three operations; read, write, and compare-and-swap. Five instances of the key-value store are spun up using Docker Compose, as well as a [Jepsen control node](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing/Dockerfile.control). The Jepsen control node then connects to the cluster via TCP to make requests, and to individual nodes via SSH to inject faults such as crashes (literally `kill -9 <pid>`).

One of the cool things about the Jepsen test here is that it uses [LazyFS](https://github.com/dsrhaslab/lazyfs), a filesystem which can be used to simulate data loss, which is typically hard to simulate using Docker as far as I understand. Then, [Jepsen can have our key-value store nodes mount LazyFS](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing/jepsen/src/raft_register/core.clj#L49). The combination of Jepsen and LazyFS has revealed some extra bugs, which is great!

Jepsen then [checks that the client interactions are representative of strict serializability](https://github.com/LaurentRDC/distributed-consensus/blob/f2c8c59ad4289c603c65adc84499a0423bcecff3/jepsen-testing/jepsen/src/raft_register/core.clj#L273), even in the presence of faults. This counts as a double-check on my homegrown linearizability checker, which is extra nice.

### Concrete findings

Using all of the testing techniques above, here are some fun bugs I've uncovered, from easy-to-find to hard-to-find:

* `io-sim` demonstrated [a race condition that testing in IO didn't show](https://github.com/LaurentRDC/distributed-consensus/commit/340508d964b44b2cb4be8c2906c276ecaae14131);
* Using linear temporal logic and deterministic simulation testing, [it was revealed that I forgot to durably persist cluster votes to disk](https://github.com/LaurentRDC/distributed-consensus/commit/7a16f620963a151b213a056d08c05a12286f5012), leading to double-votes;
* Crashed nodes were rarely, but deterministically, extremely slow to recover due to a [log-catchup backoff strategy that started from the beginning on every retry](https://github.com/LaurentRDC/distributed-consensus/commit/3e428252d233f291797fcccc723c9bb5916fc111);
* Injecting network partitions showed that, [leaders never stepped down](https://github.com/LaurentRDC/distributed-consensus/commit/50cc064e8e7c2da286bb403f8d93e0772acef294), leading to potentially two leaders in the same term after a network partition that healed;
* Jepsen testing showed that [log entries received _while_ snapshotting could be lost in the case of a crash](https://github.com/LaurentRDC/distributed-consensus/commit/5640a083b967e5ca69d6e7bf9c54f1f152e0468f);

--------------------------

### Conclusion

This is all of the techniques that are used to ensure my implementation of Raft, `raft-consensus`, and its auxiliary libraries are experimentally correct. My initial goal of strengthening the Haskell ecosystem for distributed systems has been achieved; not only does the community have a [generic Raft implementation](https://hackage.haskell.org/package/raft-consensus), but from this effort was also born a high-performance implementation of [concurrent write-ahead logs](https://hackage.haskell.org/package/wal), and of course a [linearizability-checker](https://hackage.haskell.org/package/linearizable).

Having the testing capabilities described herein has allowed me to focus my efforts recently on _performance_. After setting up a re-implementation of [Etcd's core functionality using `raft-consensus`](https://github.com/LaurentRDC/distributed-consensus/tree/f2c8c59ad4289c603c65adc84499a0423bcecff3/throughput-benchmark), low-hanging fruits were tackled such that `raft-consensus`'s core loop is up to 25% faster than Etcd for the same exact workload, depending on the machine.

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
