# Kafka-Throughput & Playable Temporal Graph Benchmark

This application demonstrates and benchmarks both faces of Recollect (`ufs`) in one workload:

1. **Kafka-style batched firehose ingest (`POST /v1/append-batch`):** Concurrent worker threads stream supply-chain dependency and security-advisory events (`package`, `service`, `advisory`) across single-node or Raft clusters with idempotent retry duplicates (`--dup-pct`), retroactive backdated updates (`--retro-pct`), and automatic `503` failover retries.
2. **Forward log-to-graph construction & bitemporal time travel (`GET /v1/replay`, `GET /v1/reconstruct`, `GET /v1/graph`):** Tails the committed log forward from LSN 0 to materialize a live adjacency graph and compute transitive vulnerability blast radius, then replays exact historical `(known_at, valid_at)` frames to show:
   - **T1 (Release time):** Zero active advisories, zero exposed services.
   - **T2 (Retroactive CVE audit at release time):** A backdated CVE on `pkg-tls` retroactively exposes `svc-billing`, `svc-checkout`, and `svc-gateway`.
   - **T2 (Post-upgrade pin drift):** Upgrading `pkg-tls` from rev 1 to rev 2 causes Recollect to emit a `Changed` reference observation on stale pins.
   - **T3 (Post-retraction cleanup):** Retracting a false-positive advisory clears its exposure and flags a `Retracted` reference observation on `audit-ticket-1`.

## Run against a local 5-node Raft cluster

```sh
# 1. Start a 5-node local Raft cluster
dune exec bin/recollect_raft.exe -- local up --dir /tmp/recollect-bench

# 2. Run a 10,000-event batched firehose + forward graph replay + 5/5 parity check
dune exec applications/graph_bench/recollect_graph_bench.exe -- \
  --nodes http://127.0.0.1:7421,http://127.0.0.1:7422,http://127.0.0.1:7423,http://127.0.0.1:7424,http://127.0.0.1:7425 \
  --events 10000 --batch-size 100 --workers 6

# 3. Clean up
dune exec bin/recollect_raft.exe -- local down --dir /tmp/recollect-bench
```

## Run against a single-node server

```sh
dune exec bin/recollectd.exe -- --dir /tmp/recollect-single --port 7420
dune exec applications/graph_bench/recollect_graph_bench.exe -- \
  --url http://127.0.0.1:7420 --events 10000 --batch-size 100 --workers 4
```

Pass `--json` for machine-readable throughput, latency percentiles, replay rate, playback frames, and `BLAKE2B-256` parity output.

## Related graph applications

- [Zero-projection iterated agent graph walking & vector predicates](../iter_walk/readme.md):
  orient (`/v1/catalog`), enter via quantized vector similarity (`POST /v1/index/search`,
  with Google Gemini / OpenAI / offline `/v1/replay` embeddings), and walk
  bidirectional `/v1/graph` neighborhoods directly over HTTP or stdio MCP.
- [KuzuDB temporal graph projector](../kuzu/readme.md):
  export any `(known_at, valid_at)` snapshot to KuzuDB CSVs + `load.cypher` for
  multi-hop Cypher analytics and Kuzu Explorer visualization.
