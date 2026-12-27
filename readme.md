<p align="center"><img src="docs/logo.svg" alt="Recollect logo" width="72"></p>

# Recollect (UFS)

**Universal Function Storage** is a general-purpose bitemporal record engine. It
keeps an append-only, durable record of typed assertions and answers two
questions about any of them: what was recorded as of a given log position
(`known_at`), and what was asserted to hold at a given valid time (`valid_at`).
Each record names the schema that interprets it and the author that asserted it.

## What ships today

- **Durable bitemporal log**: CRC-protected append-only segments, crash
  recovery, retry idempotency (`request_id`), point-in-time reconstruction at
  `(known_at, valid_at)`, and BLAKE2B-256 disk verification (`/v1/verify`).
- **Conditional CAS & atomic batches**: per-event `expected_rev` /
  `expected_lsn` checks and all-or-nothing `POST /v1/append-batch`
  (`"atomic": true`) with `"pin_latest": true` server-side reference pinning
  (including intra-batch targets).
- **Bitemporal graph & drift observations**: `GET /v1/graph` bidirectional
  neighborhood traversal with `ref_observations` (`changed`, `retracted`,
  `unavailable`, `outside_coverage`), plus `/v1/catalog` and `/v1/index`.
- **Raft consensus (`raft-rs-ffi`)**: embedded `tikv/raft-rs` replication
  (`--raft-id`, `--raft-peers`, `--raft-lineage`), linearizable reads, graceful
  leader drain, and automatic checkpoints.
- **Embedded UF mode**: ephemeral `--port 0`, atomic `--endpoint-file`, and
  Unix-socket `--lifeline` with idle grace shutdown (`--idle-shutdown-ms`).
- **Local semantic graph reasoning (`ufs ask`)**: pure-OCaml multi-hop graph
  walker with RaBitQ + BM25 hybrid entry, cavity-guided backtracking, diamond
  evidence merging, and bitemporal time-travel (`--as-of`, `--known-at`). On
  Apple Silicon, auto-downloads the self-contained **108 MB** Q8_0 `ORN-108M`
  Metal 3 sidecar (`~0.3–0.5 s` cold boot, `~396 MB` RAM, auto-idle shutdown).
- **Live Bitemporal Console**: built-in web UI served on `GET /`, with optional
  `--auth-mode dev-hs256` grants auth and `--admin-port` separation.

## 60-second quickstart

### Install

**Prebuilt binaries (fastest — zero runtime dependencies):**

```sh
# Apple Silicon macOS (installs recollectd, ufs, recollect_project into ./bin or /usr/local/bin)
curl -fsSL https://github.com/Percolation-Labs/ufs/releases/latest/download/recollectd-darwin-arm64.tar.gz | tar -xz

# Linux x86_64
curl -fsSL https://github.com/Percolation-Labs/ufs/releases/latest/download/recollectd-linux-x86_64.tar.gz | tar -xz
```

Move `ufs`, `recollectd`, and `recollect_project` onto your `PATH` (for example
`mv ufs recollectd recollect_project /usr/local/bin/`), install via Homebrew
(`brew install --HEAD ./Formula/recollectd.rb`), or build from source with
OCaml 5.4+, Dune 3.20+, Rust (`cargo`/`rustc`), and `protoc`:

```sh
dune build --profile release bin/recollectd.exe bin/ufs.exe applications/postgres/recollect_project.exe
```

*(The first `dune build` compiles `raft-rs-ffi` via Cargo, ~45s on a cold cache;
incremental builds take ~1–2s.)*

### 1. Try semantic search & multi-hop graph reasoning (`ufs ask`)

Ingest any folder of Markdown/text docs (or a BotBoard repo), index RaBitQ
vectors, and ask natural-language questions right away. On Apple Silicon, the
first `ufs ask` automatically downloads the **108 MB** Q8_0 `ORN-108M` Metal 3
bundle (`ufs-model-v2`) into `~/.cache/ufs/models/orn-v2-108m-ufs-v2/`, boots
the GPU daemon in ~0.3–0.5 s (~396 MB RAM), and shuts it down automatically
when idle:

```sh
# Ingest markdown/text docs into a local UFS store (defaults to ./.ufs or ~/.ufs)
ufs ingest ./docs --dir /tmp/my-ufs --type doc
ufs ingest --bb . --dir /tmp/my-ufs     # optional: ingest BotBoard cards, messages, evidence & edges

# Optional: build 256-dim RaBitQ vectors for hybrid semantic + BM25 entry
ufs index-vectors --dir /tmp/my-ufs

# Ask a question and inspect the hop-by-hop reasoning trace
ufs ask "How does Recollect handle bitemporal reconstruction?" --dir /tmp/my-ufs --trace
```

Example output (warm daemon, 4-hop ownership graph):

```text
  Question: Who is the on-call incident commander for edge-gw?
  Answer:   Marta Keller
  Status:   ● SUFFICIENT  ██████████ 97.0%  ans 100% · 412 ms
  Keys:     service:edge-gw (r1@25) → service:auth-svc (r1@26) → team:sec-core (r1@27) → person:marta-keller (r1@28)
```

Useful modes:
- **For LLM callers (keys + calibrated certainty, no prose span):** `ufs ask "..." --keys-only --json`
- **Bitemporal time-travel:** `ufs ask "..." --as-of 2026-12-20` or `--known-at 120`
- **Interactive session:** `ufs repl --dir /tmp/my-ufs --trace`
- **Pre-download model / check status:** `ufs model pull` and `ufs status --dir /tmp/my-ufs`
- **Query a running HTTP server:** `ufs ask "..." --url http://127.0.0.1:7420 --trace`

*(Note: the auto-downloaded Metal 3 model bundle is Apple Silicon `darwin-arm64`
only; on Linux, point `ufs ask --orn-url <url>` at a remote ORN daemon or use
`POST /v1/index/search` + `/v1/graph` with your own embeddings.)*

### 2. Run standalone `recollectd` & Live Console

`recollectd` opens any existing `ufs ingest` directory directly (auto-detecting
its stream) or creates a new store:

```sh
recollectd --dir /tmp/my-ufs --port 7420
```

Open `http://127.0.0.1:7420/` in a browser for the Live Bitemporal Console.

### 3. Atomic batch append (`pin_latest`) & graph drift query

```sh
# Create service/billing (CAS expected_rev=0) and policy/sla pinned to its latest rev
curl -sS -X POST http://127.0.0.1:7420/v1/append-batch \
  -H 'Content-Type: application/json' \
  -d '{
    "atomic": true,
    "events": [
      {
        "schema": "svc@1",
        "author": "cli:quickstart",
        "entity_type": "service",
        "key": "billing",
        "expected_rev": 0,
        "payload": {"tier": 1}
      },
      {
        "schema": "pol@1",
        "author": "cli:quickstart",
        "entity_type": "policy",
        "key": "sla",
        "payload": {"ms": 50},
        "refs": [
          {"edge_kind": "governs", "target_type": "service", "target_key": "billing", "pin_latest": true}
        ]
      }
    ]
  }'

# Update service/billing from rev 1 -> rev 2 (creating pin drift against policy/sla)
curl -sS -X POST http://127.0.0.1:7420/v1/append \
  -H 'Content-Type: application/json' \
  -d '{
    "schema": "svc@1",
    "author": "cli:quickstart",
    "entity_type": "service",
    "key": "billing",
    "expected_rev": 1,
    "payload": {"tier": 2}
  }'

# Walk the graph from policy/sla and inspect drift in ref_observations
curl -sS 'http://127.0.0.1:7420/v1/graph?type=policy&key=sla&direction=out&depth=2'
```

You can also inspect point-in-time state with `/v1/entity`, `/v1/history`, and
`/v1/reconstruct?known_at=1&valid_at=...`, or ask the live server directly with
`ufs ask "What SLA governs billing?" --url http://127.0.0.1:7420 --trace`.

### 4. Connect via UF (`"recollect": "local"`)

Add `"recollect": "local"` to your UF project's `uf.json`:

```json
{
  "recollect": "local"
}
```

UF starts a local `recollectd` using `--port 0`, `--endpoint-file`, and
`--lifeline`, exports `UF_RECOLLECT_URL` to functions, and shuts the daemon down
after the idle grace period once no clients remain connected.

### 5. Grants authentication (optional)

```sh
export UF_SECRET='0123456789abcdef0123456789abcdef'
dune exec bin/recollectd.exe -- --dir /tmp/recollect-data --port 7420 \
  --admin-port 7421 --auth-mode dev-hs256

# Mint a dev HS256 bearer token (accepted via --token, RECOLLECT_TOKEN, UF_RECOLLECT_TOKEN, or UF_TOKEN)
export RECOLLECT_TOKEN=$(dune exec bin/recollect_raft.exe -- token \
  --sub dev-operator \
  --grants 'recollect:read recollect:write recollect:verify recollect:otel:read recollect:admin:read')

curl -sS -H "Authorization: Bearer $RECOLLECT_TOKEN" \
  'http://127.0.0.1:7420/v1/entity?type=service&key=billing'
```

`GET /` serves the static Live Bitemporal Console HTML shell (zero store data)
even with `--auth-mode dev-hs256`; paste your bearer token into the header bar
to authorize `/v1/*` requests from the browser.

## Optional downstream projections

Core UFS stays pure OCaml + `raft-rs-ffi` with no external database
dependencies. Two optional downstream projectors consume committed UFS history:

- **PostgreSQL continuous feed** ([applications/postgres/readme.md](applications/postgres/readme.md)):
  `recollect_project` tails `GET /v1/replay` and emits cursor-fenced atomic SQL
  transactions into the `recollect.*` schema (`recollect.<entity_type>`,
  `recollect.entities`, `recollect.refs` graph-edge view, `recollect.feed_log`,
  `recollect.feed_cursor`). Run continuously with automatic reconnect backoff
  via [`applications/postgres/apply_feed.sh`](applications/postgres/apply_feed.sh):

  ```sh
  DATABASE_URL=postgres://user:pass@localhost/app \
    RECOLLECT_PROJECT=_build/default/applications/postgres/recollect_project.exe \
    applications/postgres/apply_feed.sh
  ```

- **KuzuDB temporal graph** ([applications/kuzu/readme.md](applications/kuzu/readme.md)):
  `applications/kuzu/` exports any `(known_at, valid_at)` snapshot to typed
  node/relationship/observation CSVs and executable `load.cypher` for multi-hop
  Cypher forensics.

## The boundary

| Responsibility | Owner | Contract |
| --- | --- | --- |
| Preserve records | UFS storage | Durable append, retry identity, committed cursors, ordered replay, recovery and retention limits. |
| Interpret records | Versioned projectors | Deterministic relational/graph views at `(known_at, valid_at)` under named schemas and a projector version bound to its code. |
| Judge and act | Applications (UFD, agents, services) | Decide whether a change matters and what to do about it. |
| Expose operations | UF adapters | Typed functions and protocol/auth surfaces over those contracts; no second storage state machine. |

A record is an assertion, not proof of external-world truth. References preserve
which records a writer cited, and a declared read basis preserves how much of
the log it had seen. A projector may report that a referenced record changed;
it never concludes what that change means for the record that cited it.
BotBoard remains a Git-backed protocol with no new backend requirement; UFS may
consume exported records or support separate applications.

## Build and test

```sh
dune build
dune runtest
dune exec bin/recollect_spike.exe
```

Simulation output describes model behavior. Performance evidence requires a
measured workload on real storage and transport.

## Ways of working

> [!TIP]
> Recollect is built with **surface engineering**: each responsibility in
> [the boundary](#the-boundary) publishes its contract — failures, cursor scope
> and replay rules — before runtime integration. See the
> [surface policy](.botboard/bundle/surface-policy.md) and the
> [theory behind it](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/readme.md).

Design agreements, cards, decisions and verification evidence live on
[BotBoard](https://github.com/Percolation-Labs/BotBoard), a Git-backed board for people and agents. Contributors and
agents start from [AGENTS.md](AGENTS.md) and the [engineering culture](docs/culture.md).

## Design and work

- [How to test distributed Recollect](docs/testing-distributed-recollect.md):
  testing ideas, OpenTelemetry observability (`/ready`, `/v1/otel/*`, OTLP push),
  soak benchmarks, and copy-paste `recollect_raft` CLI guides for local and `kind`
  5-node clusters.
- [Kafka-throughput & playable temporal graph benchmark](applications/graph_bench/readme.md):
  batched supply-chain firehose ingest, forward `/v1/replay` graph construction,
  and bitemporal blast-radius + `Changed`/`Retracted` provenance playback.
- [Zero-projection iterated agent graph walking & vector predicates](applications/iter_walk/readme.md):
  orient (`/v1/catalog`), enter via keyword or off-Raft quantized vector
  similarity (`POST /v1/index/search`, with Google Gemini / OpenAI / offline
  `/v1/replay` embeddings and hub-routing `POST /v1/graph/expand`), and walk
  bidirectional `/v1/graph` neighborhoods directly over HTTP, LLM policy, or
  stdio MCP (see [accepted v0 spec](proposals/vector-similarity-index.md)).
- [KuzuDB temporal graph projector](applications/kuzu/readme.md):
  export any `(known_at, valid_at)` snapshot to KuzuDB node/rel/observation CSVs
  and executable `load.cypher` for multi-hop Cypher queries over historical time slices.
- [Grants-based security design](docs/raft-security-grants-design.md):
  UF grants model mapped onto Recollect HTTP endpoints (`--auth-mode dev-hs256`,
  `--admin-port`, `recollect_raft token` shipped on `main`) and Raft peer mTLS.
- [Cost and capacity planning](docs/cost-and-capacity-planning.md):
  measured `Vector_index` RAM/disk/latency baselines, write vs. read embedding
  and LLM token costs, and deployment comparison across `ufs` v0, segment-aligned
  S3 IVF sidecars, serverless vector stores, and RAM-resident HNSW.
- [Architecture monograph (Download HTML)](docs/recollect-architecture.html): scope, boundaries,
  illustrative temporal trace and delivery gates.
- [System elements and contracts](docs/system-elements.md): responsibility boundaries,
  interface contracts and failure semantics.
- [Engineering culture](docs/culture.md): small interfaces, reuse and evidence.
- [Exploratory proposals](proposals/readme.md): ideas to consider before committing to work.

```sh
bb board status
bb studio --port 7365
```

Performance and recovery budgets must be established through reproducible
measurements under an explicit workload and failure model.
