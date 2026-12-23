<p align="center"><img src="docs/logo.svg" alt="Recollect logo" width="72"></p>

# Recollect (UFS)

**Universal Function Storage** is a general-purpose bitemporal record engine. It
keeps an append-only, durable record of typed assertions and answers two
questions about any of them: what was recorded as of a given log position, and
what was asserted to hold at a given valid time. Each record names the schema
that interprets it and the author that asserted it.

The same contract serves event and topic retention, audit trails, entity
history with retroactive correction, change feeds into relational and columnar
stores, and agentic memory: observations, plans, tool results and decisions
recorded with what their writer had read. Decision tracking is one
application of the engine, not its purpose.

**Work in progress. These documents describe the target design; implementation and verification progress live on the board.**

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

## The core journey

One node, one durable append/replay contract, one worked example:

1. Append records under a schema and author, some citing earlier records.
2. Append a retroactive correction without changing the earlier record.
3. Kill and restart the process, recover acknowledged writes and retry safely.
4. Reconstruct the view a writer had at its declared read basis and a later
   corrected view.
5. Report changed references; let an application choose whether to act.

[PostgreSQL](applications/postgres/readme.md) is an optional application example
that consumes committed records; it is outside the UFS storage core.
Replication, placement gossip,
automatic repair, cold tiering and broad query/code generation follow a correct
single-node core. Reuse established libraries where appropriate; dependency count must not weaken
the durability contract.

## Build prerequisites & quick start

Use an OCaml toolchain supporting `Digest.BLAKE256` (for example OCaml 5.4.1),
Dune 3.20 or later, and a Rust toolchain (`cargo` and `rustc`) for building the
embedded `tikv/raft-rs` C-ABI adapter (`raft-rs-ffi`). The first `dune build`
downloads Rust crates from crates.io and compiles `raft-rs-ffi` (roughly 45s on
a cold cache; subsequent incremental builds take ~1–2s).

```sh
dune build
dune runtest
dune exec bin/recollect_spike.exe
```

Simulation output describes model behavior. Performance evidence requires a
measured workload on real storage and transport.

## Run a single-node `recollectd` server

Start a durable single-node server with the built-in Live Bitemporal Console on
`GET /`:

```sh
dune exec bin/recollectd.exe -- --dir /tmp/recollect-data --port 7420
```

Open `http://127.0.0.1:7420/` in a browser for the Live Bitemporal Console, or
use `curl` directly:

```sh
# 1. Append a bitemporal record
curl -sS -X POST http://127.0.0.1:7420/v1/append \
  -H 'Content-Type: application/json' \
  -d '{
    "request_id": "req-1",
    "schema": "example.sensor.temp@1",
    "author": "cli:quickstart",
    "entity_type": "sensor.temp",
    "key": "node-1",
    "commit_ts_ms": 1000,
    "valid_from_ms": 1000,
    "payload": "temp_c=42"
  }'

# 2. Read the latest entity state
curl -sS 'http://127.0.0.1:7420/v1/entity?type=sensor.temp&key=node-1'

# 3. Walk the entity's revision history
curl -sS 'http://127.0.0.1:7420/v1/history?type=sensor.temp&key=node-1&limit=25'

# 4. Reconstruct the relational snapshot at (known_at, valid_at)
curl -sS 'http://127.0.0.1:7420/v1/reconstruct?known_at=1&valid_at=1000'
```

To enable UF-compatible grants authentication and separate the admin listener
(shipped on `main`):

```sh
export UF_SECRET='0123456789abcdef0123456789abcdef'
dune exec bin/recollectd.exe -- --dir /tmp/recollect-data --port 7420 \
  --admin-port 7421 --auth-mode dev-hs256

# Mint a dev HS256 bearer token (accepted via --token, RECOLLECT_TOKEN, UF_RECOLLECT_TOKEN, or UF_TOKEN)
export RECOLLECT_TOKEN=$(dune exec bin/recollect_raft.exe -- token \
  --sub dev-operator \
  --grants 'recollect:read recollect:write recollect:verify recollect:otel:read recollect:admin:read')

curl -sS -H "Authorization: Bearer $RECOLLECT_TOKEN" \
  'http://127.0.0.1:7420/v1/entity?type=sensor.temp&key=node-1'
```

`GET /` serves the static Live Bitemporal Console HTML shell (zero store data)
even with `--auth-mode dev-hs256`; paste your bearer token into the header bar
to authorize `/v1/*` requests from the browser.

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
