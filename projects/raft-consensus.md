---
user: LaurentRDC
name: raft-consensus
owner: LaurentRDC
repo_name: distributed-consensus
description: A Haskell framework for building Raft-based systems
repository: https://github.com/LaurentRDC/distributed-consensus
---

<a href="http://hackage.haskell.org/package/raft-consensus" target="_blank">
    <img src="https://img.shields.io/hackage/v/raft-consensus.svg">
</a>

`raft-consensus` is a framework to build systems based on the [Raft distributed consensus algorithm](https://raft.github.io). Features include:

* Generic over persistence and networking. Bring your own persistence or networking stacks, while `raft-consensus` encodes the core algorithm logic;
* Built-in support for deterministic simulation testing. `raft-consensus` is stress-tested in a variety of random scenarios, with faults injected (e.g. network partitions or crashes), while a monitor checks that algorithm properties are always respected;
