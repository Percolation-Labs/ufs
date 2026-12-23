# Vector predicates as a subtle way into the log

**Status:** accepted (v0 implemented — BotBoard card `vector-predicates-v0`).

> **v0 Decision:** Shipped Tier 1 as a lean, pure-OCaml derived index
> (`lib/vector_index.ml`, `lib/http_vector.ml`) completely off the Raft write
> path: CRC32C-checked `<dir>/vectors.rcl` sidecar, strict `(model_id, dims)`
> space isolation, deterministic Walsh-Hadamard + 1-bit RaBitQ binary
> quantization with symmetric int8 rescoring, pre-filtered bitemporal
> `POST /v1/index/search` (with RRF hybrid fusion and honest `indexed_up_to_lsn`
> / `unindexed_tail_count` disclosure), hub-routing `POST /v1/graph/expand`,
> and an async `/v1/replay` embedder worker in `applications/iter_walk/`.
> See [docs/cost-and-capacity-planning.md](../docs/cost-and-capacity-planning.md)
> for measured RAM/disk/latency baselines and dollar cost comparisons across
> deployment tiers. Tiers 2–3 (immutable segment-aligned IVF/SPFresh sidecars
> and sharded read pools) and UF `[@embed]` PPX attributes remain follow-on phases.

## Problem and benefit

Recollect's iterated graph-walking API (`/v1/catalog`, `/v1/index`, `/v1/graph`,
`/v1/entity`, `/v1/history`) lets agents explore bitemporal records directly over
HTTP without projecting into SQL or a separate graph database. Today, the entry
probe (`GET /v1/index`) matches exact scalar payload fields
(`field=severity&value=critical`) or case-insensitive keyword tokens
(`q=checkout+latency`).

Keyword and field probes miss when a caller's phrasing diverges from stored
records—for example, asking *"why did payments stall during certificate
rotation?"* when the incident payload says *"checkout latency spike and TLS
handshake resets."* Adding lightweight **vector predicates** completes the
iterated-query loop without turning Recollect into a traditional RAG vector
database:

- **Not a one-shot RAG engine:** Traditional RAG chunks documents into blobs,
  maintains RAM-heavy mutable HNSW graphs, and hopes top-`k` cosine similarity
  contains the final answer. That fails silently on superseded decisions,
  retracted claims, and multi-hop dependencies.
- **A subtle "way in" to the log:** Here, similarity is a supporting predicate
  with two narrow jobs: (1) landing the agent on 5–10 plausible anchor nodes
  when exact keys or words are unknown, and (2) optionally ordering a
  high-degree hub's neighbors during `/v1/graph` expansion so the agent walks
  the highest-signal branch first. Truth, bitemporal visibility, provenance
  (`Changed`/`Retracted`), and witness verification remain Recollect's job.

Declaring embedded text fields directly on OCaml domain types in UF keeps the
developer surface typed while keeping Recollect's storage core lean and
model-agnostic.

## Possible approach

### 1. Typed field annotations in OCaml (UF)

Extend UF topic records with a declarative field attribute naming which text
fields carry vector predicates (and optionally which embedding profile owns
that vector space):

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

This is a schema declaration, not a write-path RPC. `Recollect.record` keeps
committing compact, deterministic `RCL1` frames through Raft with zero model
calls, nondeterminism, or float bloat inside consensus.

### 2. Compact quantized vectors instead of a mutable HNSW vector database

Because vector predicates are an **entry cue** into an iterative walk (where
landing in the right neighborhood at ~95% recall is plenty) rather than an
exhaustive 99.9%-recall RAG store, we can avoid mutable RAM-heavy HNSW graphs
entirely by combining two modern techniques:

1. **Matryoshka truncation + RaBitQ 1-bit binary quantization:**
   - A raw 1536-dim `float32` vector costs **6,144 bytes** (often 10× larger
     than the JSON frame itself).
   - **RaBitQ** compresses vectors to 1 bit per dimension with mathematically
     bounded distance error ($O(1/\sqrt{D})$) and no heavy Product Quantization
     codebooks: a 1024-dim vector shrinks to **~136 bytes**, and paired with
     256-dim **Matryoshka** truncation it shrinks to **~32 bytes** (32×–128×
     compression).
   - **1,000,000 binary vectors occupy only 32–136 MB** and can be scanned via
     bitwise `XOR + POPCNT` in milliseconds, optionally rescoring only the top
     50–100 candidates with higher-precision vectors if needed.
2. **Pre-filtered scan beats HNSW graph starvation on bitemporal data:**
   - Graph indexes like HNSW suffer from "scattered islands" when strict
     predicates (tenant grants, `entity_type`, `known_at`, `valid_at`,
     retractions) filter out 90%+ of nodes—forcing complex workarounds like
     ACORN or `pgvector` iterative graph scans.
   - Because binary codes are tiny and flat, Recollect can evaluate its exact
     `(known_at, valid_at, entity_type, grants)` predicate *first* (producing a
     live bitmask or key set) and score only the authorized, live candidates
     directly—guaranteeing zero temporal or grant leakage and zero recall cliffs
     under selective filters.

### 3. Distributed scaling via log + immutable segment sidecars (Turbopuffer pattern)

Recollect's existing storage topology—an append-only active log (`Disk_store`)
that rolls into immutable sealed segments (`Segment.t`) exported to cold object
storage (`Cold_exporter` Arrow/Parquet)—already matches the **object-storage-first
WAL + cluster/IVF** architecture pioneered by systems like Turbopuffer and
LanceDB:

- **Tier 1 — Hot active tail + compact in-RAM binary index (up to ~1M–5M records):**
  An async worker tails `/v1/replay?after_lsn=...`, batches text fields for
  `[@embed]` schemas, and writes compact RaBitQ/binary codes into a derived
  index keyed by `(stream, entity_type, key, rev, lsn, field)` inside an
  explicit `(model_id, dims, metric)` namespace. Queries scan the tiny binary
  index directly over live, grant-filtered keys—no HNSW, no Raft overhead.
- **Tier 2 — Immutable segment-aligned IVF/SPFresh sidecars (replicated clusters):**
  When a Recollect segment seals, one background job builds an immutable
  centroid/IVF (or SPFresh-style posting-list) + RaBitQ sidecar once and stores
  it alongside the sealed cold segment in object storage. Replicas never
  duplicate embedding API calls or replicate megabytes of floats through Raft;
  they pull/cache only the 2–4 matching centroid byte ranges via HTTP range
  fetches (plus a tiny brute-force scan over the unsealed hot tail for near-zero
  lag).
- **Tier 3 — Sharded stateless read workers (large scale):**
  When total corpus size outgrows one node's cache, stateless read workers
  partition sealed vector sidecars by `entity_type` or LSN range and run
  scatter-gather top-`k` merge, still handing exact `(entity_type, key)`
  anchors back to Recollect for bitemporal graph expansion.

### 4. Query surface: vector predicates in iterative searches

Keep the HTTP surface narrow so agents compose vector likeness with exact
filters and graph hops:

- **Entry probe (`POST /v1/index/search` or extended `/v1/index`):** Accepts an
  optional `vector` (plus required `model_id`) alongside `q`, `field`/`value`,
  `entity_type`, `known_at`, `valid_at`, and `limit`—fusing keyword and vector
  hits (e.g. Reciprocal Rank Fusion) into the exact same lightweight
  `node_summary` envelopes (`out_degree`, `in_degree`, `payload_preview`) that
  feed `/v1/graph`.
- **Optional hub-routing cue (`POST /v1/graph/expand` or `rank_vector`):** When
  expanding a high-degree node with `limit=N`, optionally ranks candidate 1-hop
  neighbors by similarity to the agent's current sub-question so the frontier
  prioritizes relevant branches without hydrating the whole neighborhood.
- **Honest freshness boundary:** Every vector-assisted response reports
  `indexed_up_to_lsn` alongside `known_at` (and can keyword-scan the unindexed
  tail `(indexed_up_to_lsn, known_at]`) so an agent never confuses async
  embedding lag with `ABSENT_IN_SCOPE`.

## Costs and open questions

- **Who embeds the query text?** Keeping HTTP read handlers free of outbound
  model calls and API keys—accepting pre-computed query vectors at Recollect's
  storage boundary while the agent harness, MCP server, or UF layer embeds the
  query string—preserves Recollect's strict security and latency boundary.
- **Model upgrades and space isolation:** Vectors are only comparable within
  the exact `(model_id, dims, metric)` space that produced them. Refuse queries
  targeting a mismatched model space; decide how parallel spaces and throttled
  historical backfills work during model migrations.
- **Rescore storage trade-off:** Pure 1-bit RaBitQ is often sufficient for an
  entry cue, while optional int8/float16 rescoring on the top-100 improves
  ordering at the cost of storing full/truncated vectors in cold object storage.
  Measure recall on real Recollect walk benchmarks before paying for rescore
  storage.
- **Pure OCaml vs. minimal SIMD helper:** Bitwise `XOR + POPCNT` over 32–136
  byte codes is straightforward in OCaml (or a tiny ~50-line C stub using
  compiler `__builtin_popcountll`), avoiding heavy C++/Rust ANN libraries until
  segment-aligned IVF scale actually demands them.
- **Grant isolation:** Shared vector sidecars must never reveal keys or
  distances for streams or records the caller's grants cannot read.

## Revisit when

Revisit when real iterated-walk workloads demonstrate concrete recall gaps from
keyword (`q=`) and scalar field probes on natural-language corpora. Start with
the smallest concrete spike—an async `/v1/replay` worker storing Matryoshka +
RaBitQ binary codes (no HNSW) paired with an entry-probe endpoint feeding
`/v1/graph`—and measure recall, memory footprint, and `indexed_up_to_lsn` lag
before introducing UF `[@embed]` PPX attributes or multi-node IVF sidecars. No
implementation is scheduled by this proposal.
