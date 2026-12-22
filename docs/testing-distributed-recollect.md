# How to Test Distributed Recollect

This guide explains **how we test distributed Recollect (UFS)** and gives you a
single CLI (`recollect_raft`) to launch, observe, control, and test a 5-node
Raft topology both **locally on your laptop** and **in Kubernetes (`kind`)**.

> **Security & grants auth (shipped on `main`):** Phase 1 UF-compatible
> grants auth (`--auth-mode dev-hs256`, `--auth-secret`, `--auth-stream-grant`,
> `--admin-port` / `--admin-base-port`, `recollect_raft token`, `--token`, and
> `RECOLLECT_TOKEN` / `UF_RECOLLECT_TOKEN` / `UF_TOKEN`) is available out of
> the box. See [raft-security-grants-design.md](raft-security-grants-design.md)
> for the full grant table and transport mTLS architecture.

---

## 1. The Ideas Behind Testing Distributed Recollect

Distributed storage bugs rarely show up on happy-path unit tests. They appear
when a leader crashes right after flushing a WAL frame, when a follower lags far
enough behind to need a snapshot during a membership change, or when a client
retries an append against a different node during a network split.

We test Recollect across **four layers**, from fast deterministic simulation up
to real 5-pod Kubernetes clusters:

1. **Deterministic sans-I/O protocol simulation (`test_raft_core`):**
   Because the Raft engine sits behind the pure-OCaml boundary `Raft_core.S`
   (`lib/raft_core.mli`), our simulator (`test/raft_sim.ml`) drives 3- and
   5-node clusters in memory with seeded packet drops, reorders, partitions,
   and restarts. Every failure is 100% reproducible by seed and runs in
   milliseconds.
2. **Real-disk durability & recovery (`test_raft_storage`, `test_raft_ops`):**
   Exercises the real CRC32C Raft WAL (`lib/raft_wal.ml`), atomic `Disk_meta`
   v4 cursors, torn-tail truncation vs. fail-closed committed corruption,
   streaming sealed-segment snapshots, persistent dynamic peer endpoints,
   `/ready`, OpenTelemetry OTLP metrics/traces, and concurrent
   identical-`request_id` waiters.
3. **Live multi-process local cluster (`recollect_raft local`, `test_raft_cluster`, `test_raft_adversary`):**
   Runs five real `recollectd` OS processes over real TCP sockets and real disk
   directories, testing `SIGKILL` crashes, restarts, follower forwarding,
   live HTTP fault injection, and 5+1 membership replacement.
4. **Real Kubernetes `kind` 5-node StatefulSet (`recollect_raft kind`, `deploy/kubernetes/raft-smoke.sh`, `test_k8s_raft`):**
   Tests the exact containerized image, headless peer DNS
   (`publishNotReadyAddresses: true`), `--raft-id auto` StatefulSet ordinal
   parsing, `/ready` quorum-aware readiness probes, `PodDisruptionBudget`,
   PVC retention across pod deletions, and live chaos testing across all 5 pods.

### The Two Live Test Suites (Run on Both Local and `kind`)

Both topologies run the **same two live test suites**:

- **Smoke test (`--suite smoke`):** Proves the operational happy path and
  failover contract. It waits for a 5-voter leader, appends durable records
  with provenance (`request_id`, `schema`, `author`) through both followers and
  the leader, checks idempotent retry deduplication, records a temporal
  reconstruction hash, transfers Raft leadership (`/v1/raft/transfer-leader`),
  hard-kills/deletes the newly elected leader, waits for recovery, and verifies
  identical temporal state and byte-for-byte `BLAKE2B-256` digest parity across
  all 5 nodes (`/v1/verify`).
- **Adversary test (`--suite adversary` / `bin/raft_adversary.ml`):** Tries to
  *break* the cluster strictly over its public HTTP and `/v1/raft/*` APIs.
  While concurrent writer threads hammer all five nodes, a nemesis thread
  injects asymmetric partitions, majority/minority splits isolating the leader,
  20% packet loss, 15% duplication, 25ms latency, 300ms node pauses, leader
  transfers, and forced snapshots. It continuously checks six invariants:
  1. **Lineage unity:** every committed receipt echoes the single cluster lineage.
  2. **Unique LSN assignment:** no two `request_id`s share an LSN, and no
     `request_id` ever receives two different LSNs.
  3. **UF retry contract:** appends only ever return `200 OK` or `503 Service
     Unavailable` under faults—never `3xx` redirects or `4xx` non-leader errors.
  4. **Cross-node idempotency & conflict:** replaying a committed `request_id`
     to another node returns `200` with `deduplicated=true` and the exact same
     LSN; mutating the payload for that `request_id` returns `409 Conflict`.
  5. **Linearizable reads (`ReadIndex`):** reading a newly committed key from
     another node returns either `503` (if partitioned) or `200` with
     `lsn >= ack_lsn`—never `404` or stale data.
  6. **Convergence:** after healing all faults, every node converges to
     identical `(records, last_lsn, blake2b_256)` on `/v1/verify` and every
     acknowledged write reads back identically.

### Observability & Control Surfaces

Every `recollectd` Raft node exposes human- and machine-readable observability
out of the box:

- `GET /v1/raft/status` — JSON role, leader ID, term, commit/applied/WAL
  indices, voters, learners, active peers, store LSN/record count, counters
  (`leader_changes`, `proposals_ok/failed`, `reads_ok/failed`,
  `snapshots_exported/installed`), and active injected faults.
- `GET /ready` — Quorum-aware readiness probe (`200 OK` only when a live Raft
  `ReadIndex` barrier succeeds; `503 Service Unavailable` when booting, paused,
  or partitioned from quorum). Used by Kubernetes `readinessProbe`.
- `GET /health` — Process liveness check (`200 OK` once HTTP is bound). Used by
  Kubernetes `startupProbe` and `livenessProbe`.
- `GET /v1/otel/metrics` — OpenTelemetry OTLP/HTTP JSON (`resourceMetrics`)
  for all `recollect.raft.*` and `recollect.store.*` gauges and monotonic sums.
- `GET /v1/otel/traces` — OpenTelemetry OTLP/HTTP JSON (`resourceSpans`) for
  recent Raft spans (`raft.append`, `raft.forward_append`, `raft.read_barrier`,
  `raft.transfer_leader`, `raft.snapshot`, `raft.install_snapshot`) with W3C
  `traceparent` propagation.
- **OTLP push export:** pass `--otel-endpoint http://127.0.0.1:4318` (or set
  `OTEL_EXPORTER_OTLP_ENDPOINT`) to push OTLP/HTTP JSON batches to any
  OpenTelemetry Collector (`/v1/metrics` and `/v1/traces`).
- `GET /v1/verify` — Full on-disk chain verification returning
  `(records, last_lsn, blake2b_256)`.
- `POST /v1/raft/{transfer-leader,snapshot,conf-change,faults}` — Operator
  control and fault participation (`/v1/raft/faults` returns `403 Forbidden`
  unless `--raft-fault-api` is explicitly enabled).

---

## 2. Quick Start: Automated Offline & In-Process Suite

Prerequisites: OCaml 5.4.1+ (with `Digest.BLAKE256`), Dune 3.20+, and Rust
(`cargo`/`rustc`) with crates.io network access on the first build (~45s initial
`raft-rs-ffi` compile; incremental builds take ~1–2s).

First verify the compiler, unit tests, deterministic simulator, storage tests,
operational tests, and live multi-process tests:

```sh
dune build
dune runtest
```

---

## 3. Running & Testing the Local 5-Node Topology

Use `bin/recollect_raft.exe` to launch and inspect five real `recollectd`
processes on `127.0.0.1` (HTTP ports `7421..7425`, Raft ports `7521..7525`,
state under `/tmp/recollect-local`).

### Launch with observability & fault control

```sh
dune exec bin/recollect_raft.exe -- local up --fault-api
```

This spawns 5 nodes, waits for leader election and `/ready` on all 5, and prints
a live table of roles, terms, WAL ranges, committed LSNs, readiness, and faults.

### Observe what is happening in real time

Open a second terminal and watch the cluster live:

```sh
dune exec bin/recollect_raft.exe -- watch
```

Or run one-shot inspections:

```sh
dune exec bin/recollect_raft.exe -- status
dune exec bin/recollect_raft.exe -- otel --node 1            # OpenTelemetry OTLP metrics
dune exec bin/recollect_raft.exe -- otel --traces --node 1   # OpenTelemetry OTLP traces
dune exec bin/recollect_raft.exe -- verify
```

To push live metrics and traces to a local OpenTelemetry Collector (for example
Jaeger or Grafana `otel-lgtm` on `http://127.0.0.1:4318`):

```sh
dune exec bin/recollect_raft.exe -- local up --fault-api --otel-endpoint http://127.0.0.1:4318
```

### Launch with UF grants auth and separated admin ports

```sh
export UF_SECRET='0123456789abcdef0123456789abcdef'

# Launch 5 nodes with data on 7421..7425, admin on 8421..8425, and HS256 grants
dune exec bin/recollect_raft.exe -- local up --fault-api \
  --admin-base-port 8421 \
  --auth-mode dev-hs256 \
  --auth-stream-grant recollect:stream:uf.events

# Mint a bearer token (read automatically from RECOLLECT_TOKEN, UF_RECOLLECT_TOKEN, or UF_TOKEN)
export RECOLLECT_TOKEN=$(dune exec bin/recollect_raft.exe -- token \
  --sub dev-operator \
  --grants 'recollect:read recollect:write recollect:verify recollect:otel:read recollect:admin:read recollect:admin:operate recollect:admin:faults recollect:stream:uf.events')

# All CLI commands automatically route admin endpoints to 8421..8425 and data endpoints to 7421..7425
dune exec bin/recollect_raft.exe -- status
dune exec bin/recollect_raft.exe -- write --node 2 --key secured --payload ok
dune exec bin/recollect_raft.exe -- read --node 5 --key secured
dune exec bin/recollect_raft.exe -- verify

# Or target explicit data + admin endpoints directly with --nodes, --admin-nodes, and --token:
dune exec bin/recollect_raft.exe -- status \
  --nodes 1@127.0.0.1:7421,2@127.0.0.1:7422,3@127.0.0.1:7423,4@127.0.0.1:7424,5@127.0.0.1:7425 \
  --admin-nodes 1@127.0.0.1:8421,2@127.0.0.1:8422,3@127.0.0.1:8423,4@127.0.0.1:8424,5@127.0.0.1:8425 \
  --token "$RECOLLECT_TOKEN"
```

### Experiment interactively (writes, reads, failover, partitions, kills)

```sh
# Write through node 2 (transparently forwarded if node 2 is a follower)
dune exec bin/recollect_raft.exe -- write --node 2 --key hello --payload world

# Linearizable read from node 5 (proves ReadIndex barrier across quorum)
dune exec bin/recollect_raft.exe -- read --node 5 --key hello

# Transfer leadership to node 3 and watch term/role shift
dune exec bin/recollect_raft.exe -- transfer --target 3
dune exec bin/recollect_raft.exe -- status

# Split nodes {1,2} from {3,4,5}: minority fails linearizable reads (503),
# majority keeps committing; then heal and verify parity
dune exec bin/recollect_raft.exe -- partition --a 1,2 --b 3,4,5
dune exec bin/recollect_raft.exe -- status
dune exec bin/recollect_raft.exe -- heal

# Hard-kill node 1 (SIGKILL), observe re-election/quorum, then restart it
dune exec bin/recollect_raft.exe -- local kill 1
dune exec bin/recollect_raft.exe -- status
dune exec bin/recollect_raft.exe -- local restart 1
dune exec bin/recollect_raft.exe -- local logs 1 --lines 20
dune exec bin/recollect_raft.exe -- verify
```

### Run BOTH tests against the local topology

```sh
# Run smoke test only
dune exec bin/recollect_raft.exe -- local test --suite smoke

# Run adversarial chaos test only
dune exec bin/recollect_raft.exe -- local test --suite adversary --rounds 40 --workers 4

# Run BOTH smoke + adversary back-to-back
dune exec bin/recollect_raft.exe -- local test --suite all

# Run a sustained throughput/latency soak benchmark (with optional background faults)
dune exec bin/recollect_raft.exe -- soak --duration 15 --workers 4 --faults
```

### Clean teardown

```sh
dune exec bin/recollect_raft.exe -- local down --clean
```

---

## 4. Running & Testing the Same 5-Node Topology on Kubernetes (`kind`)

Prerequisites: Docker daemon running, `kind`, `kubectl`, `curl`, and `jq`.

### Launch the 5-node `kind` StatefulSet

```sh
dune exec bin/recollect_raft.exe -- kind up --fault-api
```

This builds `recollect:local` via `deploy/kubernetes/dockerfile`, creates an
isolated 4-node multi-zone `kind` cluster (`deploy/kubernetes/raft-kind.yaml`),
loads the image, applies `deploy/kubernetes/raft-manifest.yaml`, enables
`--raft-fault-api` for testing, waits for StatefulSet rollout (including
quorum-aware `/ready` probes), and displays the live 5-pod Raft status table.

*(Tip: if you already built `recollect:local`, pass `--skip-build` to reuse it.)*

### Observe & control the `kind` cluster with the exact same commands

Add `--kind` to any observability or control command—`recollect_raft` opens
temporary per-pod port-forwards automatically and cleans them up on exit:

```sh
dune exec bin/recollect_raft.exe -- status --kind
dune exec bin/recollect_raft.exe -- watch --kind
dune exec bin/recollect_raft.exe -- otel --kind --node 1
dune exec bin/recollect_raft.exe -- otel --kind --traces --node 1
dune exec bin/recollect_raft.exe -- write --kind --node 4 --key k8s-key --payload durable-v1
dune exec bin/recollect_raft.exe -- read --kind --node 2 --key k8s-key
dune exec bin/recollect_raft.exe -- verify --kind

# Delete pod recollect-raft-1 (node 2) and watch PVC recovery
dune exec bin/recollect_raft.exe -- kind kill 2
dune exec bin/recollect_raft.exe -- status --kind
```

### Run BOTH tests against the `kind` cluster

```sh
# Run K8s smoke test (deploy/kubernetes/raft-smoke.sh)
dune exec bin/recollect_raft.exe -- kind test --suite smoke

# Run adversarial chaos test against all 5 port-forwarded pods
dune exec bin/recollect_raft.exe -- kind test --suite adversary --rounds 40 --workers 4

# Run BOTH smoke + adversary in one shot
dune exec bin/recollect_raft.exe -- kind test --suite all
```

You can also run the underlying shell script directly if you prefer:

```sh
KUBECONFIG=/tmp/recollect-raft-kind.kubeconfig \
  RAFT_ADVERSARY_CMD='./_build/default/bin/raft_adversary.exe --nodes "$RAFT_NODES" --rounds 40 --workers 4' \
  sh deploy/kubernetes/raft-smoke.sh kind-recollect-raft-demo
```

### Clean teardown

```sh
dune exec bin/recollect_raft.exe -- kind down
```
