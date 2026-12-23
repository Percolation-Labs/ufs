# Zero-Projection Iterated Agent Graph Walking

Agents can walk Recollect's bitemporal graph directly over HTTP — **without
projecting into SQL tables, Neo4j, or KuzuDB** — using Percolate's
orient → index retrieve → node expand loop (*Queries That Find Their Way*):

```text
1. Orient         GET /v1/catalog?known_at=K&valid_at=V
                  -> discovers entity types, scalar payload fields, and edge triples
2. Index retrieve GET /v1/index?q=checkout+latency&known_at=K&valid_at=V
                  (or ?field=severity&value=critical)
                  -> returns lightweight seed envelopes with routing degrees
3. Node expand    GET /v1/graph?type=T&key=K&direction=both&depth=1&known_at=K&valid_at=V
                  -> lazy 1-hop incoming + outgoing edges, routing cues, found/unresolved,
                     and subgraph-scoped Changed/Retracted ref_observations
4. Hydrate/verify GET /v1/entity?type=T&key=K&known_at=K&valid_at=V
                  GET /v1/history?type=T&key=K&known_at=K
                  -> hydrates only the witness records needed to prove the answer
```

## Use case: Change-Control & Incident Governance Memory

`walk_scenario.ml` appends heterogeneous operational records directly into
Recollect across three bitemporal landmarks — no schema DDL, no ETL:

- **`T1` (Friday release, `valid=1500`):** `checkout-api -> http-mux -> tls-core`
  is governed by approved waiver `adr-014` under `obj-checkout-slo`, with zero
  known advisories.
- **`T2` (Monday crisis, `valid=1500` & `valid=2500`):** SEV1 `inc-404` cites a
  false-positive cache hypothesis (`clm-cache-regression -> adr-009`), while a
  backdated critical zero-day (`cve-2026-4109`, `valid_from=1000`) hits
  `tls-core` and triggers emergency superseding decision `adr-021`.
- **`T3` (Tuesday forensics, `valid=2500`):** `clm-cache-regression` is
  retracted.

Walking this graph iteratively demonstrates all four guarantees:

1. **Backtracking & provenance pruning (`T3 @ valid=2500`):** The walker starts
   from `q=checkout latency`, expands `inc-404`, sees `clm-cache-regression`
   flagged `retracted` in `ref_observations`, prunes that dead-end, and follows
   the frontier (`checkout-api -> http-mux -> tls-core <- affects <- cve-2026-4109
   <- mitigates <- adr-021`) to return a `COMPLETE` verdict with exact
   `(type, key, rev, lsn)` witnesses.
2. **Bitemporal rewind (`T1` vs `T2` at `valid=1500`):** The exact same walk
   returns `ABSENT_IN_SCOPE` at Friday's `known_at=T1` (proving closure with
   zero CVEs) and `COMPLETE` at Monday's `known_at=T2` when the backdated CVE
   becomes visible.
3. **Budget honesty (`--budget 2`):** Exhausting the expansion budget returns
   `INCOMPLETE` with the remaining frontier instead of falsely claiming absence.

## Run live

```sh
# 1. Start Recollect
dune exec bin/recollectd.exe -- --dir /tmp/recollect-walk --port 7420 --stream main

# 2. Seed and run all 4 iterated-walk demonstrations
dune exec applications/iter_walk/recollect_walk.exe -- --url http://127.0.0.1:7420 --demo

# 3. Or run a custom probe at any (known_at, valid_at)
dune exec applications/iter_walk/recollect_walk.exe -- \
  --url http://127.0.0.1:7420 --probe "checkout latency" --valid-at 2500 --budget 10
```

## Run with a real LLM policy (`π`) or as an MCP server

`agent_walk.py` (zero external Python dependencies) wraps the 5 Recollect HTTP
walk endpoints (`recollect_catalog`, `recollect_index`, `recollect_expand`,
`recollect_entity`, `recollect_history`) in two modes:

- **LLM policy mode (`--mode llm`):** Supports OpenAI-compatible APIs (OpenAI,
  OpenRouter, Groq, Ollama), Anthropic (`ANTHROPIC_API_KEY`), and Gemini
  (`GEMINI_API_KEY`). Enforces a hard Recollect tool-call `--budget` (returning
  `INCOMPLETE` with the remaining frontier on exhaustion) and verifies every
  claimed `(entity_type, key, rev, lsn)` witness against actual HTTP reads
  before accepting `COMPLETE`.
- **Stdio MCP server (`--mode mcp`):** Standard JSON-RPC 2.0 MCP server so
  Claude Code, Codex, Claude Desktop, or Antigravity can walk any live Recollect
  store directly without SQL/graph-DB projection.

```sh
# Real LLM walk (auto-detects OPENAI_API_KEY, ANTHROPIC_API_KEY, or GEMINI_API_KEY;
# or point --base-url at local Ollama e.g. http://127.0.0.1:11434/v1)
python3 applications/iter_walk/agent_walk.py \
  --mode llm --url http://127.0.0.1:7420 --valid-at 2500 --budget 12 \
  --question "Why is checkout experiencing latency spikes and what approved decision governs the compromised package?"

# Launch as a stdio MCP server (optionally pinned to --known-at / --valid-at)
python3 applications/iter_walk/agent_walk.py \
  --mode mcp --url http://127.0.0.1:7420
```

## Vector predicates as a subtle way into the log (v0)

When a question uses different vocabulary from stored records (e.g. *"payments
stall during certificate rotation"* vs *"Checkout latency spike and TLS
handshake resets"*), run the off-Raft async `/v1/replay` embedder worker to
populate Recollect's derived quantized sidecar (`<dir>/vectors.rcl`) and use
`POST /v1/index/search` (or `recollect_similar` in `agent_walk.py`) to enter
the graph:

```sh
# 1a. Google Gemini embeddings (Matryoshka outputDimensionality, RETRIEVAL_DOCUMENT/QUERY)
export GEMINI_API_KEY=...
python3 applications/iter_walk/embed_worker.py \
  --url http://127.0.0.1:7420 --fields summary --provider gemini --dims 768 --once

# 1b. Or offline deterministic local-hash (zero API keys)
python3 applications/iter_walk/embed_worker.py \
  --url http://127.0.0.1:7420 --fields summary --provider local-hash --once

# 2. Query via agent_walk.py (recollect_similar lands on inc-404, then walks /v1/graph)
python3 applications/iter_walk/agent_walk.py --mode mcp --url http://127.0.0.1:7420 \
  --embed-provider gemini --embed-model gemini-embedding-001@768
```
