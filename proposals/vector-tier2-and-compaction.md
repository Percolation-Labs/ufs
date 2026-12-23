# Vector Scale Tier 1.5 Compaction and Tier 2 Segment IVF Sidecars

**Status:** exploratory (follows accepted Tier 1 v0 in [vector-similarity-index.md](vector-similarity-index.md) and sizing thresholds in [docs/cost-and-capacity-planning.md](../docs/cost-and-capacity-planning.md)).

## Problem and benefit

Recollect's v0 off-Raft vector sidecar (`lib/vector_index.ml`, `<dir>/vectors.rcl`)
scans pre-filtered live rows linearly using 1-bit RaBitQ `XOR + POPCNT` plus
symmetric `int8` rescoring. That stays fast and tiny up to ~250K–500K live
records per stream (2.13 ms @ 10K 256d, 17.24 ms @ 50K 256d, ~814 B/vec RAM).

Three scaling limits appear beyond that range or on multi-node Raft clusters:

1. **Per-node duplicate embedding work:** Running `embed_worker.py` against each
   replica duplicates embedding API spend and sidecar I/O across 3–5 nodes.
2. **Sidecar bloat & hex overhead:** `vectors.rcl` is append-only hex-framed
   (~647 B/vec at 256d) and retains superseded/retracted revision entries across
   restarts, lengthening cold reload (~5.3s extrapolated at 1M rows).
3. **Linear scan ceiling:** Above ~500K live records per stream, flat bitwise
   scanning crosses ~170–340 ms and host RAM reaches ~814 MB/1M vectors.

## Possible approach

Stage the scaling path in two clean tiers without touching Raft consensus or
`RCL1` frames:

1. **Tier 1.5 (small local efficiency pass):**
   - Switch `vectors.rcl` framing from hex text to raw length-prefixed CRC32C
     binary (roughly halving disk size and cold-reload time).
   - Add an offline/background sidecar compaction step that prunes entries for
     superseded revisions when callers only need head/window recall, or optional
     binary-only mode (dropping `int8` rescore to ~100–150 B/vec RAM).
2. **Tier 2 (Turbopuffer / SPFresh immutable segment IVF sidecars on S3):**
   - When a Recollect `Segment.t` seals, one elected worker embeds its frames
     once, builds an immutable centroid/IVF + RaBitQ posting-list sidecar bound
     by content digest, and uploads it alongside the cold segment on S3.
   - All Raft replicas fetch/cache only the 2–4 matching centroid byte ranges
     via HTTP range reads, combining them with a tiny in-RAM scan over the
     unsealed hot tail so lag stays near zero and API calls never duplicate.

## Costs and open questions

- **Bitemporal rewind vs. compaction:** Pruning superseded revision vectors from
  `vectors.rcl` breaks historical `known_at` vector rewind (such as the `T1`/`T2`/`T3`
  Cloud Forensics trace). Any compaction policy must explicitly declare its
  vector-history retention window rather than silently dropping old revisions.
- **Centroid training & recall drift:** Static per-segment IVF centroids avoid
  global re-clustering, while cross-segment scatter-gather increases S3 GET
  fanout if segments are small. Measure S3 range-read cost vs. cold-segment size.
- **External consumer alternative:** Past 10M+ multi-tenant records, tailing
  `/v1/replay` into a managed serverless vector store (such as Turbopuffer) and
  post-filtering against Recollect `(known_at, valid_at)` may beat owning IVF
  machinery inside `ufs`.

## Revisit when

Revisit when a real workload hits any sizing trigger in
[docs/cost-and-capacity-planning.md](../docs/cost-and-capacity-planning.md):
pre-filtered `POST /v1/index/search` p95 exceeds `50–100 ms`, `vectors.rcl` RAM
exceeds 25% of host memory, cold reload exceeds `5 s`, or multi-node embedding
API spend justifies shared S3 segment sidecars. No implementation is scheduled
by this proposal.
