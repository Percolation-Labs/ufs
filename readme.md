# Recollect (UFS)

**Universal Function Storage** — a lightning-fast, append-only **bitemporal log** written in **OCaml**, from which a relational model (and its causal graph) that is true at any time *t* can be reconstructed quickly and robustly.

> **Append at NVMe speed. Reconstruct truth at time *t*. Model later.**

## Objective & Remit

Recollect is the durable memory layer for **Universal Functions (UF)**, **BotBoard**, and **UFD** agent decision systems.

Most distributed databases drown in complexity trying to deliver planet-scale active-active mutable OLTP. Real teams operate in **enterprise-scale present-time reality**: 1 node on day one, scaling to 3–30 fast NVMe peers in one region across three racks or availability zones, holding gigabytes to tens of terabytes of operational memory while needing **wriggle room** to decide later what deserves a PostgreSQL table, what archives to cold Parquet, and what gets omitted.

Recollect chooses its battles explicitly:

- **No PostgreSQL in the critical path.** Postgres is an optional downstream materialized projection — never a failure point for Recollect writes or recovery.
- **No distributed multi-key ACID transactions or mutable B-tree tables.** Pure append-only 64 MiB segments eliminate lock managers and vacuum pauses.
- **No JVM, ZooKeeper, Kafka, NATS, or etcd required.** One single OCaml binary (`recollect`), starting on 1 node and scaling peer-to-peer with an auto-elected 3-peer embedded metadata ring.
- **Bitemporal memory and graphs from logs are first-class.** Every frame carries System Time (`(epoch, lsn)`, `commit_ts_ms`), Valid Time (`valid_from_ms`, `valid_to_ms`), a backward `prev_key_lsn` revision pointer, and typed `refs[]` graph edges.

## Why OCaml?

Recollect is implemented in **OCaml** even when lower-level languages could squeeze out raw microseconds on day one:

1. **One toolchain with Universal Functions.** UF's compiler, PPX (`[@@uf.store]`, `[@@uf.bitemporal]`, `[@@uf.edge]`), lockfile (`uf-proto.lock`), and storage runtime share exact types and algebraic invariants.
2. **Correctness by construction.** Exhaustive pattern matching on quorum states, fencing epochs, CRC verification, and bitemporal fold transitions prevents entire classes of distributed-systems bugs.
3. **Clean 6-RPC engine boundary.** The storage node protocol is intentionally kept to 6 minimal RPCs (`Append`, `Read`, `GetKey`, `Fence`, `Seal`, `FetchSegment`) so performance-critical I/O paths can use thin C stubs (`pread`/`pwrite`/`fdatasync`/`CRC32C`) or an alternative drop-in node implementation later without changing a single wire or disk invariant.

## Architecture & Reading

- **Interactive Monograph:** [docs/recollect-architecture.html](docs/recollect-architecture.html) — full design essay covering historical lessons (BookKeeper, LogDevice, Cassandra/Scylla, Redpanda, Datomic, Bitcask, TigerBeetle), strategic subtraction, peer-on-node topology, interactive bitemporal/graph trace, and failure/catastrophe recovery times.
- **System Elements & Contracts:** [docs/system-elements.md](docs/system-elements.md) — module boundaries, invariants, 6-RPC protocol, and PR/commit structure.
- **Engineering Culture:** [docs/culture.md](docs/culture.md) — OCaml conventions, BotBoard workflow, and simulation-first verification rules.

## System Elements

| Element | Module | Responsibility |
| --- | --- | --- |
| **Integrity** | `lib/crc.ml` | CRC32C frame checksums, hash chaining (`prev_frame_crc`), and segment digests. |
| **Bitemporal Frame** | `lib/frame.ml` | Immutable record envelope: `(epoch, lsn)`, `prev_key_lsn`, `rev`, `commit_ts_ms`, `valid_from_ms`, `valid_to_ms`, typed causal `refs[]`, tombstones, and omission receipts. |
| **Segment Engine** | `lib/segment.ml` | Append-only segment with `Append`, quorum `Fence`, and `Seal` writing `(min_valid_ms, max_valid_ms)` pruning bounds, key/edge indexes, and segment digest. |
| **Storage Peer** | `lib/node.ml` | 6-RPC peer node (`Append`, `Read`, `GetKey`, `Fence`, `Seal`, `FetchSegment`), O(1) Bitcask keydir, O(k) revision history walk, SWIM appetite score, and fault-injection hooks. |
| **Peer Quorum Cluster** | `lib/cluster.ml` | Embedded 3-peer metadata CAS ring (`get`/`cas`/`list`), parallel `E=3, Qw=3, Qa=2` writes, `LAC` piggybacking, gray-failure tolerance, zombie fencing, and autonomous `FetchSegment` repair. |
| **Time-*t* Reconstructor** | `lib/reconstruct.ml` | Fast bitemporal relational reconstruction at `(known_at, valid_at)` via segment-bound pruning + deterministic fold, plus causal graph and stale-decision detection. |
| **v0.00001 Spike** | `bin/recollect_spike.ml` | Runnable 3-node simulation demonstrating bitemporal ingestion, time-*t* reconstruction, causal graph staleness, gray failure, node crash, zombie fencing, and SHA-verified peer repair. |

## Quickstart (v0.00001 3-Node Simulation Spike)

Requires OCaml 5+ and Dune 3+ (zero external opam dependencies).

```sh
dune build
dune runtest
dune exec bin/recollect_spike.exe
```

## BotBoard Coordination

This repository uses BotBoard (`bb`) for schematic-first design agreement and module ownership:

```sh
bb board status
bb studio --port 7365
python3 .botboard/audit.py ufs ada ben
```
