<p align="center">
  <img src="docs/logo.svg" alt="Recollect logo" width="72">
</p>

<h1 align="center">Recollect (UFS)</h1>

<p align="center">
  <strong>Universal Function Storage</strong> — a pure-OCaml bitemporal record engine with Raft consensus, typed graph drift, and local Apple Silicon semantic graph reasoning.
</p>

<p align="center">
  <a href="#quickstart">Quickstart</a> ·
  <a href="#1-semantic-search--graph-reasoning-ufs-ask"><code>ufs ask</code></a> ·
  <a href="#2-standalone-server--live-console">Live Console</a> ·
  <a href="#architecture--boundary">Architecture</a> ·
  <a href="#what-ships-today">What Ships Today</a> ·
  <a href="#design--documentation">Docs</a>
</p>

---

Recollect keeps an append-only, durable log of typed assertions and answers two
questions about any record: what was recorded as of a given log position
(`known_at`), and what was asserted to hold at a given valid time (`valid_at`).
Every record carries the schema that interprets it, the author that asserted it,
and optional pinned references to other records.

## Quickstart

### Install

Download prebuilt `ufs`, `recollectd`, and `recollect_project` binaries with
zero runtime dependencies:

```sh
# Apple Silicon macOS
curl -fsSL https://github.com/Percolation-Labs/ufs/releases/latest/download/recollectd-darwin-arm64.tar.gz | tar -xz

# Linux x86_64
curl -fsSL https://github.com/Percolation-Labs/ufs/releases/latest/download/recollectd-linux-x86_64.tar.gz | tar -xz
```

Move the binaries onto your `PATH` (for example `mv ufs recollectd recollect_project /usr/local/bin/`).

<details>
<summary>Alternative: Homebrew or build from source</summary>

```sh
# Homebrew (HEAD)
brew install --HEAD ./Formula/recollectd.rb

# From source (OCaml 5.4+, Dune 3.20+, Rust, protoc; ~45s cold Cargo build, ~1–2s incremental)
dune build --profile release bin/recollectd.exe bin/ufs.exe applications/postgres/recollect_project.exe
```

</details>

### 1. Semantic search & graph reasoning (`ufs ask`)

Ingest a folder of Markdown/text docs (or a BotBoard repo), optionally index
RaBitQ vectors, and ask natural-language questions directly against the log. On
Apple Silicon, the first `ufs ask` automatically downloads the **108 MB** Q8_0
`ORN-108M` Metal 3 bundle (`ufs-model-v3`) into `~/.cache/ufs/models/`, boots in
~0.3–0.5 s (~396 MB RAM), and shuts down automatically when idle:

```sh
ufs ingest ./docs --dir /tmp/my-ufs --type doc
ufs ingest --repo . --dir /tmp/my-ufs     # full repository graph (code, contracts, tests, docs, git & BB + RaBitQ)
ufs ingest --bb . --dir /tmp/my-ufs       # optional: BotBoard cards, messages, evidence & edges
ufs index-vectors --dir /tmp/my-ufs       # optional: 256-dim RaBitQ vectors for hybrid entry
ufs ask "How does Recollect handle bitemporal reconstruction?" --dir /tmp/my-ufs --trace
ufs graph map --dir /tmp/my-ufs           # instant CSR map, plus `find`, `show --symbol`, `walk`, `brief`
```

Example output on a 4-hop ownership graph (warm daemon):

```text
  Question: Who is the on-call incident commander for edge-gw?
  Answer:   Marta Keller
  Status:   ● SUFFICIENT  ██████████ 97.0%  ans 100% · 412 ms
  Keys:     service:edge-gw (r1@25) → service:auth-svc (r1@26) → team:sec-core (r1@27) → person:marta-keller (r1@28)
```

| Mode | Command |
| --- | --- |
| LLM caller (keys + calibrated certainty) | `ufs ask "..." --keys-only --json` |
| Bitemporal time-travel | `ufs ask "..." --as-of 2026-12-20` or `--known-at 120` |
| Interactive REPL | `ufs repl --dir /tmp/my-ufs --trace` |
| Query a live HTTP server | `ufs ask "..." --url http://127.0.0.1:7420 --trace` |
| Pre-fetch model / inspect store | `ufs model pull` and `ufs status --dir /tmp/my-ufs` |

> [!NOTE]
> The auto-downloaded Metal 3 model bundle is Apple Silicon (`darwin-arm64`)
> only. On Linux, point `ufs ask --orn-url <url>` at a remote ORN daemon or use
> `POST /v1/index/search` + `/v1/graph` with your own embeddings.

### 2. Standalone server & Live Console

`recollectd` opens any existing `ufs ingest` directory directly (auto-detecting
its stream) or initializes a new store:

```sh
recollectd --dir /tmp/my-ufs --port 7420
```

Open `http://127.0.0.1:7420/` for the built-in Live Bitemporal Console.

### 3. Atomic batches (`pin_latest`) & graph drift

```sh
# Create service/billing (CAS expected_rev=0) and policy/sla pinned to its latest rev
curl -sS -X POST http://127.0.0.1:7420/v1/append-batch \
  -H 'Content-Type: application/json' \
  -d '{
    "atomic": true,
    "events": [
      {
        "schema": "svc@1", "author": "cli:quickstart",
        "entity_type": "service", "key": "billing", "expected_rev": 0,
        "payload": {"tier": 1}
      },
      {
        "schema": "pol@1", "author": "cli:quickstart",
        "entity_type": "policy", "key": "sla",
        "payload": {"ms": 50},
        "refs": [{"edge_kind": "governs", "target_type": "service", "target_key": "billing", "pin_latest": true}]
      }
    ]
  }'

# Advance service/billing rev 1 -> rev 2 (creating pin drift against policy/sla)
curl -sS -X POST http://127.0.0.1:7420/v1/append \
  -H 'Content-Type: application/json' \
  -d '{"schema":"svc@1","author":"cli:quickstart","entity_type":"service","key":"billing","expected_rev":1,"payload":{"tier":2}}'

# Walk the graph from policy/sla and inspect drift in ref_observations
curl -sS 'http://127.0.0.1:7420/v1/graph?type=policy&key=sla&direction=out&depth=2'
```

Inspect point-in-time state via `/v1/entity`, `/v1/history`, and
`/v1/reconstruct?known_at=1&valid_at=...`, or query the live server with
`ufs ask "What SLA governs billing?" --url http://127.0.0.1:7420 --trace`.

### 4. Embedded UF mode & grants auth

Add `"recollect": "local"` to your UF project's `uf.json`:

```json
{ "recollect": "local" }
```

UF starts a local `recollectd` with `--port 0`, `--endpoint-file`, and
`--lifeline`, exports `UF_RECOLLECT_URL`, and shuts the daemon down after the
idle grace period.

<details>
<summary>Optional: Grants authentication (<code>--auth-mode dev-hs256</code>)</summary>

```sh
export UF_SECRET='0123456789abcdef0123456789abcdef'
recollectd --dir /tmp/my-ufs --port 7420 --admin-port 7421 --auth-mode dev-hs256

# Mint a dev HS256 bearer token (accepted via --token, RECOLLECT_TOKEN, UF_RECOLLECT_TOKEN, or UF_TOKEN)
export RECOLLECT_TOKEN=$(dune exec bin/recollect_raft.exe -- token \
  --sub dev-operator \
  --grants 'recollect:read recollect:write recollect:verify recollect:otel:read recollect:admin:read')

curl -sS -H "Authorization: Bearer $RECOLLECT_TOKEN" \
  'http://127.0.0.1:7420/v1/entity?type=service&key=billing'
```

`GET /` serves the static Live Console shell even with auth enabled; paste your
bearer token into the header bar to authorize browser requests.

</details>

---

## Downstream projections

Core UFS stays pure OCaml + `raft-rs-ffi` with no external database
dependencies. Two optional projectors consume committed history:

- **PostgreSQL continuous feed** ([applications/postgres/readme.md](applications/postgres/readme.md)): `recollect_project` tails `/v1/replay` into cursor-fenced `recollect.*` tables (`entities`, `refs`, `feed_log`, `feed_cursor`) with automatic reconnect via [`apply_feed.sh`](applications/postgres/apply_feed.sh).
- **KuzuDB temporal graph** ([applications/kuzu/readme.md](applications/kuzu/readme.md)): exports any `(known_at, valid_at)` snapshot to typed node/edge/observation CSVs and executable `load.cypher`.

```sh
DATABASE_URL=postgres://user:pass@localhost/app \
  RECOLLECT_PROJECT=recollect_project \
  applications/postgres/apply_feed.sh
```

## Architecture & boundary

| Responsibility | Owner | Contract |
| --- | --- | --- |
| Preserve records | UFS storage | Durable append, retry identity, committed cursors, ordered replay, recovery and retention limits. |
| Interpret records | Versioned projectors | Deterministic relational/graph views at `(known_at, valid_at)` under named schemas and a projector version. |
| Judge and act | Applications (UFD, agents, services) | Decide whether a change matters and what to do about it. |
| Expose operations | UF adapters | Typed functions and protocol/auth surfaces over those contracts; no second storage state machine. |

A record is an assertion, not proof of external-world truth. References record
what a writer cited, and a declared read basis records how much of the log it
had seen. Projectors report drift; applications decide what it means.

## What ships today

- **Durable bitemporal log** — CRC-protected append-only segments, crash recovery, `request_id` idempotency, `(known_at, valid_at)` reconstruction, and BLAKE2B-256 verification (`/v1/verify`).
- **Atomic batches & CAS** — `expected_rev` / `expected_lsn` checks and atomic `POST /v1/append-batch` with server-side `"pin_latest": true` reference pinning.
- **Bitemporal graph & drift** — bidirectional `GET /v1/graph` traversal with `ref_observations` (`changed`, `retracted`, `unavailable`, `outside_coverage`), plus `/v1/catalog` and `/v1/index`.
- **Local semantic graph reasoning (`ufs ask`)** — multi-hop walker with RaBitQ + BM25 entry, cavity-guided backtracking, diamond merging, and a 108 MB Q8_0 Apple Silicon Metal 3 sidecar.
- **Raft consensus (`raft-rs-ffi`)** — embedded `tikv/raft-rs` replication, linearizable reads, graceful leader drain, mTLS peer auth, and automatic checkpoints.
- **Embedded UF mode & Live Console** — ephemeral `--port 0`, atomic `--endpoint-file`, Unix-socket `--lifeline`, built-in web UI on `GET /`, and optional HS256/OIDC grants auth.

## Design & documentation

- [Architecture monograph (HTML)](docs/recollect-architecture.html): core scope, bitemporal boundaries, and delivery gates.
- [System elements and contracts](docs/system-elements.md): responsibility boundaries, interface contracts, and failure semantics.
- [Iterated graph walking & vector predicates](applications/iter_walk/readme.md): RaBitQ vector entry, bidirectional `/v1/graph` walking, and HTTP/MCP agent guides ([v0 spec](proposals/vector-similarity-index.md)).
- [Testing distributed Recollect](docs/testing-distributed-recollect.md): 5-node local/`kind` Raft CLI guides, OTel observability, and soak benchmarks.
- [Grants-based security design](docs/raft-security-grants-design.md): UF JWT/OIDC grants auth, `--admin-port` separation, and Raft peer mTLS.
- [Cost and capacity planning](docs/cost-and-capacity-planning.md): measured `Vector_index` RAM/disk/latency baselines and deployment tradeoffs.
- [Temporal graph benchmark](applications/graph_bench/readme.md): firehose ingest and bitemporal `Changed`/`Retracted` blast-radius playback.
- [KuzuDB temporal graph projector](applications/kuzu/readme.md): export `(known_at, valid_at)` snapshots to CSV and executable `load.cypher`.
- [Engineering culture](docs/culture.md): small interfaces, reuse, and measured evidence.
- [Exploratory proposals](proposals/readme.md): early design ideas before committing to work.

## Build, test & ways of working

```sh
dune build
dune runtest
dune exec bin/recollect_spike.exe
```

> [!TIP]
> Recollect is built with **surface engineering**: each responsibility in
> [Architecture & boundary](#architecture--boundary) publishes its contract —
> failures, cursor scope, and replay rules — before integration. See the
> [surface policy](.botboard/bundle/surface-policy.md) and
> [theory](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/readme.md).

Design agreements, cards, decisions, and verification evidence live on
[BotBoard](https://github.com/Percolation-Labs/BotBoard). Contributors and
agents start from [AGENTS.md](AGENTS.md) and [docs/culture.md](docs/culture.md):

```sh
bb board status
bb studio --port 7365
```
