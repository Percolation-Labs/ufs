# Typed vector similarity index for semantic graph entry

**Status:** exploratory.

## Problem and benefit

Recollect's iterated graph-walking API (`/v1/catalog`, `/v1/index`, `/v1/graph`,
`/v1/entity`, `/v1/history`) lets agents explore bitemporal records directly over
HTTP without projecting into SQL or an external graph database. Today, the
entry probe (`GET /v1/index`) matches exact scalar payload fields
(`field=severity&value=critical`) or case-insensitive keyword tokens
(`q=checkout+latency`).

Keyword and field probes break down when a caller's question uses different
vocabulary from the stored records—for example, asking *"why did payments stall
during certificate rotation?"* when the incident payload says *"checkout latency
spike and TLS handshake resets."* Adding vector similarity ("likeness") search
completes the Percolate query loop: an embedding lands the agent on semantically
close seed nodes, and Recollect's deterministic, bitemporal graph and revision
history take over from there.

Declaring which text fields should be indexed directly on OCaml domain types in
UF would keep the developer contract typed and explicit while keeping Recollect's
append-only core model-agnostic.

## Possible approach

### 1. Typed field annotations in OCaml (UF)

Extend UF topic record declarations with an explicit field attribute indicating
which string fields are eligible for vector indexing (and optionally which
embedding profile/model owns that vector space):

```ocaml
type incident = {
  incident_id : string;
  severity : string;
  summary : string [@embed];
  notes : string [@embed];
  valid_from_ms : int;
}
[@@topic "ops.incidents"] [@@version 1]
```

The attribute is a schema declaration, not an inline RPC inside the write path.
`Recollect.record` continues committing the raw typed JSON frame via Raft with
zero model latency or nondeterminism in consensus.

### 2. Keep embeddings off the Raft write path

A 1536-dimensional `float32` vector is ~6 KiB—often an order of magnitude larger
than the JSON payload itself—and generating it calls an external or GPU model.
Embeddings should therefore be treated as **derived, reproducible projections**
built asynchronously by tailing the committed log (`GET /v1/replay?after_lsn=...`),
never stored in the Raft WAL or replicated via Raft snapshots.

Each indexed vector entry is keyed by `(stream, entity_type, key, rev, lsn,
field)` inside an explicit `(model_id, dims, metric)` namespace so different
models are never mixed silently.

### 3. Completing the HTTP entry-probe contract

Add a similarity mode to `/v1/index` (or `POST /v1/index/similar`) returning
the same lightweight `node_summary` routing envelopes (`out_degree`,
`in_degree`, `payload_preview`) that agents already pass straight into
`GET /v1/graph?direction=both&depth=1`:

- **Inputs:** query text or pre-computed query vector, required `model_id`,
  optional `entity_type`, `field`, `k`, and bitemporal `(known_at, valid_at)`.
- **Bitemporal and grant post-filtering:** ANN candidates are intersected with
  the pinned `(known_at, valid_at)` snapshot and caller grants before returning,
  so future (`lsn > known_at`), expired, tombstoned, retracted, or unauthorized
  records never leak—widening the ANN candidate fetch when stale hits are
  filtered out.
- **Explicit freshness disclosure:** Every response carries `indexed_up_to_lsn`
  alongside `known_at` (and optionally falls back to keyword scanning over the
  unindexed tail `(indexed_up_to_lsn, known_at]`), so an agent never confuses
  embedding lag with `ABSENT_IN_SCOPE`.

### 4. Distributed indexing tiers

Because distributed vector indexing is materially more complex than single-node
exact indexes, consider a staged progression behind a narrow `Vector_index.S`
interface (mirroring `Raft_core.S`):

1. **Optional external projector (smallest useful start):** An application under
   `applications/` tails `/v1/replay`, embeds `[@embed]` fields in batches,
   writes vectors to an optional vector engine (e.g. Qdrant, LanceDB, or
   pgvector), and hands `(entity_type, key)` anchors back to Recollect's
   `/v1/graph`. Core `ufs` stays pure OCaml with zero new runtime dependencies.
2. **Segment-aligned immutable ANN sidecars (replicated clusters):** When a
   Recollect segment seals (`Segment.t`), build one immutable ANN sidecar
   (`HNSW` / `IVF-PQ`) alongside the cold Arrow/Parquet export (`Cold_exporter`)
   plus a small in-memory flat index for the active hot tail. Immutable sealed
   segments mean immutable vector shards: workers build each shard once, push it
   to object storage, and replicas pull or mmap it without multiplying embedding
   API calls across Raft peers.
3. **Sharded scatter-gather read pool (large scale):** When total vector memory
   exceeds one node, partition sealed vector shards across stateless index
   readers (by `entity_type`, hash, or LSN range) behind a scatter-gather merger
   that still delegates bitemporal visibility and graph expansion to Recollect.

## Costs and open questions

- **Model upgrades and space isolation:** Changing embedding models invalidates
  distance comparability. Should a store maintain dual `(model_id, dims)` spaces
  during backfill, and how is historical re-embedding rate-limited and billed?
- **Bitemporal selectivity vs. ANN recall:** If 90% of historical revisions in an
  ANN shard are superseded or retracted at `(known_at, valid_at)`, top-`k`
  post-filtering can under-deliver unless the index supports iterative widening
  or separates live-head indexes from historical segment shards.
- **Grant and tenant leakage:** Shared embedding spaces must enforce stream and
  read-grant boundaries before returning node keys or similarity scores—never
  returning distances for records the caller cannot read.
- **Query-time embedding ownership:** Should Recollect accept only pre-computed
  query vectors (keeping HTTP read handlers free of outbound model calls and
  credentials), or delegate query embedding to an agent runtime / UF layer?
  Accepting vectors at the storage boundary and embedding text in the client or
  UF layer is much cleaner for security and latency isolation.
- **Dependency and binary discipline:** Pure OCaml handles brute-force or simple
  quantized search for tens of thousands of vectors, while million-scale ANN
  typically implies a C/Rust FFI binding or an external index service. Define
  the scale threshold before introducing another native dependency.

## Revisit when

Revisit when real iterated-walk workloads demonstrate concrete recall gaps from
keyword (`q=`) and scalar field probes on natural-language corpora, with
measured corpus sizes and acceptable `indexed_up_to_lsn` lag. Prototype Option 1
(an async `/v1/replay` consumer + similarity seed service feeding `/v1/graph`)
first before committing to core storage, UF PPX attributes, or distributed ANN
sharding. No implementation is scheduled by this proposal.
