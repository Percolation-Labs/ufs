# Cost and Capacity Planning for Recollect (`ufs`)

This guide helps UF/S operators and future UFS planning agents estimate
**write costs, read costs, RAM, disk, and monthly infrastructure spend** across
Recollect's storage core, Raft replication, and vector-predicate deployment
options.

> **Measurement & pricing basis:** Micro-benchmark figures were measured on
> `ufs` `main` (`lib/vector_index.ml`, OCaml 5.5 native, local Apple Silicon)
> and cloud/API list prices were checked on **23 December 2026** (AWS US-East
> On-Demand, OpenAI, Google Gemini API, and Turbopuffer published rates).

## 1. Core `ufs` baseline (without vector predicates)

Core Recollect stores compact, CRC32C-chained `RCL1` frames in rolling sealed
segments (`Disk_store`) with optional Raft consensus (`recollect_raft`) and cold
Arrow/Parquet export (`Cold_exporter`):

- **Disk per committed record:** roughly `200–500 B` for typical typed UF JSON
  events (`~270 MB` measured for 1,000,000 frames across 9 rolled segments).
- **Sustained write throughput (measured):** `132,205 frames/s` single-node
  (`1M` frames, `bin/recollect_scale_bench.exe --extreme`), `32,626 events/s` on
  a 5-node local Raft cluster (`250,011` events, `4.81 s` multi-segment snapshot
  catch-up with 5/5 BLAKE2B-256 parity, `19.2 ms` graceful leader drain),
  `22,244 frames/s` forward replay.
- **Extreme read-time latency (measured via `bin/recollect_read_bench.exe`, Apple Silicon, OCaml 5.4 native):**

| Live Scale (Nodes / Edges) | 1-Hop / 5-Hop Walk | 500-Deg Hub + Drift | 8-Thread Walk QPS | Keyword / Compound / Field (`/v1/index`) | Sem Join (`20 pol × 70% svc`) | Sem Expand (Edges+20pol / Pure-Sem) | Vector 256d Exact (100% / 10% / 1%) |
|---|---:|---:|---:|---:|---:|---:|---:|
| **50K / 70K** | 0.023 / 0.025 ms | 0.311 ms | **306,111/s** | **0.06 / 0.23 / 0.04 ms** | **0.74 ms** | 0.29 / **1.18 ms** | **1.69 / 0.14 / 0.03 ms** |
| **200K / 280K** | 0.023 / 0.025 ms | 0.326 ms | **247,048/s** | **0.26 / 1.34 / 0.17 ms** | **4.41 ms** | 0.28 / **7.31 ms** | **10.37 / 0.65 / 0.09 ms** |
| **500K / 700K** | **0.023 / 0.024 ms** | **0.307 ms** | **260,080/s** | **0.47 / 2.91 / 1.29 ms** | **11.90 ms** | **0.28 / 17.02 ms** | **33.49 / 7.79 / 0.22 ms** |

- **5,000,000-frame & 10,000,000-frame opt-in scale regimes (measured via `bin/recollect_5m_bench.exe` & `bin/recollect_read_bench.exe`, defaults unchanged for sub-1M):**
  - **Unboxed slicing-by-8 Castagnoli CRC32C (`lib/crc.ml`) + single-pass `Frame.make_and_encode` + zero-allocation `Frame.verify_raw` / `Digest.BLAKE256.subbytes` flat-buffer verifier + bounded 8-FD read pool (`Disk_io.Fd_pool`) + `KD2` active-segment fenceposts (`--hot-segments 2`):**
    - **5,000,000 frames** (19 × 64 MiB segs, **1,269.0 MB** incl. 65.9 MB `.hint`s): sustained ingest **`199,040 f/s`** (`25.1 s`), flat bounded heap **`685–739 MB`** (`820 MB` peak); **Tier-1 restart: `72.2 ms` at `113 MB` heap** (`356×` faster than `25.7 s`!); **Tier-2 crash restart: `1,177–1,309 ms`** (`593 MB`); **Tier-3 zero-sidecar 8D raw recovery: `7,937–8,017 ms`** (`3.2×` faster); **8D parallel `verify_disk`: `1,723 ms`** (**`736 MB/s`**, `11.5×` faster than `19.8 s`!); **cold `replay(1000)`: `0.83 ms`**; **cold `history_walk(20)`: `0.64 ms`**; **head `Checkpoint.save`: `284 ms`**; **`ckpt+delta(1000)`: `253.5 ms`**.
    - **10,000,000 frames** (37 × 64 MiB segs, **2,516.7 MB** incl. 131.8 MB `.hint`s): sustained ingest **`193.6K–200.3K f/s`** (`49.9–51.7 s`), flat bounded heap **`684–795 MB`** (`884 MB` peak); **Tier-1 restart: `81.9 ms` at `118 MB` heap** *(O(live_keys) constant from 5M → 10M!)*; **Tier-2 crash restart: `1,565 ms`** (`905 MB`); **Tier-3 zero-sidecar 8D raw recovery: `16.18 s`**; **8D parallel `verify_disk`: `3,718 ms`** (**`677 MB/s`** full CRC32C + canonical framing + chain + BLAKE2B-256 across all 10M frames!); **cold `replay(1000)`: `0.76–2.47 ms`**; **cold `history_walk(20)`: `0.57–0.58 ms`** (**`96×` faster** than `55.8 ms`!); **head `Checkpoint.save`: `316.6 ms`**; **`ckpt+delta(1000)`: `277.7–296.1 ms`** (`2.25×` faster!).
  - **Fast 500K `Reconstruct`, dense CSR `Walk_index`, parallel `Walk_text_index`, & ~1 ms live delta (`--incremental-index`):** Two-level `by_type` hash fold (zero `composite_key` allocations), O(N) strictly-sorted input fast path, 8-domain parallel row merge-sort, and per-row sorted edge emission cut 500K-node / 700K-edge `full_fold` from **3,580 ms → 1,403.4 ms** (`2.55×` faster); dense CSR arrays + two-level `Str_tbl` build 500K `Walk_index.create` in **434–477 ms** (`239K–260K` walk QPS on 8 threads); 8-domain `Walk_text_index.create` runs in **553–568 ms** (`3.8×` faster than `2,142 ms`); `--incremental-index` advances a 500,027-node `Walk_index` + `Walk_text_index` across `+200` live writes in **`0.96–1.05 ms`** (post-delta kw **`0.09–0.10 ms`**).
  - **Opt-in coarse binary IVF (`--vector-ivf-nlist N --vector-ivf-nprobe P`) + read-only `Bigarray` `Vector_mmap` sidecar (`Vector_index.save_mmap`):** Sub-1M defaults stay exact (`Vector_flat`); at **500K × 256d**, 8-domain IVF (`256/24`) builds in **511.7 ms** and drops 100% search from **29.33 ms → 0.69 ms p50** and 10% from **7.31 ms → 0.25 ms p50**; at **1,000,000 × 256d**, Exact is **16.5–17.7 ms p50** (100%) / **0.36–0.40 ms** (1%), in-RAM 8D IVF (`512/24`, build **1,851 ms**) hits **0.79–0.92 ms p50** (100%) / **0.36–0.39 ms** (10%), and read-only off-heap **`Vector_mmap` (`357.3 MB` 64 KiB-aligned `.vmap`) attaches in `2.44–4.64 ms` with `0.0 MB` OCaml GC heap delta** (**`0.80 ms p50` at 100%, `0.29 ms p50` at 10%**, **20/20 = 100% top-1 recall**, and exact `(known_at, valid_at)` + grant pre-filtering).

  *Notes:* `Walk_index` precomputes O(1) adjacency, degree, per-type lists, and
  drift observations once per cached snapshot, plus a bounded lazy per-field
  index (up to 8 fields/snapshot); `Walk_text_index` builds a lazy per-type
  inverted token index with exact Bayardo prefix filtering and key-alpha
  separation (zero false negatives); `Vector_flat` caches a contiguous
  LSN-indexed packed binary matrix for exact Stage-1 scans. Warm `/v1/catalog`
  is `<= 0.001 ms`.
- **Compute floor (AWS Graviton3 `m7g`, US-East On-Demand):**
  - Single-node dev/small prod: `1× m7g.medium` (1 vCPU, 4 GiB RAM) ≈ **$29/mo** + EBS `gp3` ($0.08/GB-mo).
  - 3-node Raft HA cluster: `3× m7g.medium` ≈ **$87/mo** + 3× EBS `gp3`.
  - 5-node Raft HA cluster: `5× m7g.large` (2 vCPU, 8 GiB RAM) ≈ **$300/mo** + 5× EBS `gp3`.

Because embeddings live **off the Raft write path** in derived projections
built by tailing `GET /v1/replay`, vector predicates add **zero consensus
latency, zero Raft WAL amplification, and zero snapshot bloat** to the core.

## 2. Measured `ufs` v0 vector predicate footprint (`Vector_index`)

Measured directly against [lib/vector_index.ml](../lib/vector_index.ml)
(deterministic Walsh-Hadamard + 1-bit RaBitQ binary shortlist + symmetric `int8`
rescore + CRC32C-checked `<dir>/vectors.rcl` sidecar):

| Scale & Dimensions | Ingest Rate | RAM Footprint | Disk (`vectors.rcl`) | Pre-Filtered Search | Cold Reload |
|---|---:|---:|---:|---:|---:|
| **10K records @ 256-dim** | 76,500 vec/s | 7.8 MB (814 B/vec) | 6.2 MB (646 B/vec) | **2.13 ms** | 48 ms |
| **10K records @ 768-dim** | 30,400 vec/s | 16.3 MB (1,711 B/vec) | 17.8 MB (1,862 B/vec) | **2.43 ms** | 126 ms |
| **50K records @ 256-dim** | 91,000 vec/s | 38.8 MB (813 B/vec) | 30.9 MB (647 B/vec) | **17.24 ms** | 264 ms |
| **1M records @ 256-dim** *(extrap.)* | ~80K vec/s | ~814 MB | ~647 MB | ~340 ms *(linear)* | ~5.3 s |

### Sizing formulas (v0 linear binary+int8)

For `N` live embedded field entries at dimension `D` (`pad = next_pow2(D)`):

- **Binary code size:** `bin_bytes = ((pad + 63) / 64) * 8` (`32 B` at 256-dim, `128 B` at 768-dim).
- **v0 RAM estimate:** `~815 B/vec` at 256-dim, `~1,710 B/vec` at 768-dim (includes `int8` rescore bytes, OCaml `Hashtbl` overhead, and row keys).
- **v0 Disk estimate (`vectors.rcl` hex sidecar):** `~650 B/vec` at 256-dim, `~1,860 B/vec` at 768-dim. Switching `vectors.rcl` to raw binary framing halves disk; a binary-only mode (dropping `int8` rescore) drops RAM to `~100–150 B/vec`.
- **Latency scaling:** Stage 1 is linear bitwise `XOR + POPCNT` (`~0.34 ms` per 1,000 live candidate rows at 256-dim); Stage 2 only rescores the top `max(32, 4*k)` shortlist, so 768-dim adds only `~0.3 ms` over 256-dim at 10K rows. Pre-filtering by `entity_type`, `field=value`, or `(known_at, valid_at)` reduces scanned candidates proportionally.

## 3. Write costs vs. Read costs

Assuming an average of **100 tokens** per embedded record summary/notes and
**20 tokens** per vector query prompt:

| Cost Line Item | Unit Rate | 100K records | 1M records | 10M records |
|---|---|---:|---:|---:|
| **Write embed — OpenAI `text-embedding-3-small`** | $0.02/1M ($0.01 batch) | **$0.20** ($0.10) | **$2.00** ($1.00) | **$20.00** ($10.00) |
| **Write embed — Google `gemini-embedding-001`** | $0.15/1M (~$0.075 batch) | **$1.50** ($0.75) | **$15.00** ($7.50) | **$150.00** ($75.00) |
| **Write embed — Self-hosted (Ollama / TEI)** | $0 API (VM/GPU compute) | **$0 API** | **$0 API** | **$0 API** |
| **Read embed — 1M vector probes** (20M tokens) | same rates | **$0.40** OpenAI / **$3.00** Gemini | same | same |
| **Disk — EBS `gp3`** (256-dim `vectors.rcl`) | $0.08/GB-mo | **$0.005/mo** | **$0.05/mo** | **$0.52/mo** |
| **Cold disk — S3 Standard** (256-dim sidecars) | $0.023/GB-mo | **$0.0015/mo** | **$0.015/mo** | **$0.15/mo** |
| **Cold range reads — 1M S3 queries** (4 GETs/q) | $0.0004/1K GETs | — | **$1.60** *(cold only)* | **$1.60** *(cold only)* |

### The real read-time cost driver: agent LLM tokens

Up to millions of records, Recollect disk storage is pennies per month and
embedding writes are single-digit dollars. In an agentic investigation loop,
the dominant read cost is almost always the **LLM frontier policy (`π`)**: a
6-turn walk typically consumes `5K–15K` LLM tokens (`~$0.002–$0.05` per
investigation depending on model tier and prompt caching).

Recollect's **lazy-then-load** design directly optimizes this line item:
`POST /v1/index/search` and `GET /v1/graph` return compact `payload_preview`
envelopes and routing degrees (`in_degree`, `out_degree`), hydrating full
payloads via `/v1/entity` only for the verified witness nodes—cutting prompt
tokens roughly `5×–10×` compared to stuffing full RAG chunks into every turn.

## 4. Comparing deployment options

| Option | Infra Monthly Floor | 1M Vecs (256d) RAM / Disk | Read Latency | Bitemporal & Grant Safety | Recommended Scale |
|---|---:|---:|---:|---|---|
| **A. Recollect v0 built-in** *(shipped: `vectors.rcl` binary+int8)* | **$29/mo** (1× `m7g.medium`) or **$87/mo** (3-node Raft); **$0 extra DB** | ~814 MB RAM / ~647 MB disk | **2–17 ms** (10K–50K), ~170 ms (500K) | Exact pre-filter (0 temporal/grant leakage, 0 graph starvation) | **1K – 500K live records/stream** |
| **B. Tier-2 Segment IVF/SPFresh sidecars on S3** *(Turbopuffer pattern)* | Same Recollect nodes + **~$1–$5/mo** S3 + NVMe cache | ~50 MB hot tail RAM / ~300 MB S3 | **5–20 ms** warm NVMe, **80–150 ms** cold S3 | Exact per-segment + hot-tail bitemporal filter | **500K – 50M records** |
| **C. Recollect + External Serverless Vector Store** *(e.g. Turbopuffer via `/v1/replay`)* | Recollect + **$16/mo** Launch min ($256/mo Scale) | Managed (~$0.33/GB-mo, ~$2/GB write, ~$1/PB scan) | **10–40 ms** + 1 Recollect hop | Post-filter against Recollect `(known_at, valid_at)` | **10M – 1B+ records** or multi-tenant SaaS |
| **D. Traditional RAM-resident HNSW DB** *(float32 Pinecone / Qdrant / pgvector HNSW)* | **$100–$300+/mo** per 1M × 1536d vectors | **~9–12 GB RAM** (float32 + HNSW graph) | **5–15 ms** unfiltered (degrades under strict filters) | Hard (filtered HNSW cliffs; no native retractions/history) | Only when pure vector RAG is the primary product |

## 5. Planning decision matrix (when to pick or upgrade)

1. **Default start (Option A — `ufs` v0):** Use `embed_worker.py` with OpenAI
   `text-embedding-3-small` at 256-dim ($0.01–$0.02/1M tokens) or Google
   `gemini-embedding-001` at 256–768-dim ($0.075–$0.15/1M tokens). Zero extra
   database to operate; fits easily on the existing `recollectd` host(s) up to
   `~250K–500K` live records per stream.
2. **Trigger to optimize v0 or move to Option B (Segment IVF sidecars):**
   - Pre-filtered `POST /v1/index/search` p95 exceeds `50–100 ms`, **or**
   - `vectors.rcl` RAM exceeds ~25% of the `recollectd` host memory budget, **or**
   - Cold sidecar reload exceeds your restart SLO (`>5 s`).
3. **Trigger to add Option C (External serverless vector consumer):**
   - Total indexed vectors cross `10M+` across many tenants and you prefer
     managed elastic scan capacity while keeping Recollect as the bitemporal
     truth, graph, and witness authority.

Because vector indexes are strictly derived from `GET /v1/replay`, migrating
from Option A to Option B or Option C requires **zero changes to committed
Recollect records or UF topics**.
