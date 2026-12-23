# Multi-Raft Stream Sharding and UF Ergonomic Polish

**Status:** exploratory.

## Problem and benefit

Today one Recollect Raft group replicates a single `(lineage, stream)` pair.
That keeps consensus, linearizable reads, and bitemporal `known_at` semantics
simple (a scalar LSN orders one stream cleanly), and sustains 12,938 events/s
on a 5-node local cluster. Two follow-on needs will emerge as adoption grows:

1. **Horizontal multi-tenant scaling:** Organizations running dozens or hundreds
   of independent tenant streams will hit single-Raft write throughput, disk
   volume, or blast-radius limits if every tenant shares one consensus group.
2. **Developer & codebase ergonomics:** Declaring embedded text fields directly
   on UF OCaml topic types (`[@embed]`, sketched in
   [vector-similarity-index.md](vector-similarity-index.md)) removes manual
   `embed_worker.py --fields` configuration, and splitting the remaining 9
   files in `test/source_limits.txt` (such as `lib/disk_store.ml` at 650 lines
   and `lib/reconstruct.ml` at 538 lines) keeps module context bounded as the
   repository ages.

## Possible approach

1. **Compare two horizontal scaling topologies before building multi-Raft:**
   - **Option A (cell-based / thin routing proxy, lowest risk):** Run one
     independent 3- or 5-node Recollect Raft StatefulSet per tenant cell or
     stream shard, behind a stateless HTTP router that routes by stream name /
     `recollect:stream:<name>` grant. Zero changes to `Raft_core.S`, `Disk_store`,
     or recovery contracts.
   - **Option B (true multi-Raft inside `recollectd`):** Multiplex many Raft
     groups over one peer TCP transport and shared WAL/placement controller
     (TiKV/CockroachDB pattern). Higher density for thousands of small streams,
     significantly higher operational and testing complexity.
2. **UF `[@embed]` PPX & source-limit trim (independent P2 cleanups):**
   - Emit an `embed_fields` metadata list in UF's topic descriptor (`uf` repo)
     so `embed_worker.py` discovers fields automatically without touching core
     `RCL1` framing.
   - Split the remaining 9 `test/source_limits.txt` exceptions opportunistically
     along existing module seams (`Disk_store` staging vs. publication,
     `Reconstruct` ordering/hashing vs. 3-pass fold) only when touching those
     files.

## Costs and open questions

- **Cross-stream consistency:** Under either Option A or Option B, a single
  scalar `known_at` cannot snapshot two streams atomically. Cross-stream reads
  remain explicitly scoped by a declared read-basis cursor vector (`UFS-TIME-1`),
  and cross-stream references continue reporting `Outside_coverage`.
- **Operational complexity of multi-Raft:** Group placement, split/merge,
  leader balancing, and per-group snapshot throttling multiply the failure
  surface tested by `test_raft_adversary` and `test_raft_break`. Option A
  handles dozens of tenants with almost none of that machinery.
- **Cross-repo coordination:** UF `[@embed]` lives in `Percolation-Labs/uf`,
  not `ufs`, and should wait until real workloads validate which fields benefit
  from vector predicates.

## Revisit when

Revisit horizontal sharding when a deployment saturates a single Raft group's
write throughput or disk budget, or exceeds ~10 isolated tenants where a thin
routing proxy (Option A) becomes operationally awkward. No implementation is
scheduled by this proposal.
