# Raft Adversary: Live Cluster Stress & Fault-Injection Extension

`raft_adversary` (`bin/raft_adversary.ml`) is a standalone example extension that tries to break a live Recollect (`recollectd`) Raft cluster strictly over its public HTTP and `/v1/raft/*` node-participation APIs — with zero internal process coupling.

## Node-Participation & Fault-Injection HTTP API

Every `recollectd --raft-id ...` node exposes the standard UFS read/write endpoints plus `/v1/raft/*` control endpoints:

| Endpoint | Method | Purpose |
| --- | --- | --- |
| `/v1/raft/status` | `GET` | Node role, leader ID, term, commit/applied/WAL indices, `voters`, `learners`, `lineage`, `committed_lsn`, `snapshot_index`, `fault_api_enabled`, and active `faults`. |
| `/v1/raft/transfer-leader` | `POST` | Request leadership transfer to `{"target_id": N}` (`200 OK` or `503`). |
| `/v1/raft/snapshot` | `POST` | Trigger an immediate sealed-segment snapshot & WAL compaction (`{}`). |
| `/v1/raft/conf-change` | `POST` | Live membership change: `{"action": "add_learner" \| "add_voter" \| "remove_node", "node_id": N, "host": "...", "raft_port": P}`. |
| `/v1/raft/faults` | `POST` | Inject or clear per-node Raft transport faults (`{"reset": true}` or partial `{"blocked_peers": [...], "drop_pct": N, "dup_pct": N, "delay_ms": N, "paused": bool}`). |

> **Safety Gate:** `/v1/raft/faults` returns `403 Forbidden` unless the node is started explicitly with `--raft-fault-api`. Never enable `--raft-fault-api` on production clusters.

## Invariants `raft_adversary` Tries to Falsify

While a concurrent nemesis thread injects asymmetric partitions, symmetric majority/minority splits isolating the leader, packet loss (`20%`), duplication (`15%`), latency (`25ms`), node pause/resume (`300ms`), leadership transfers, and mid-flight snapshots, multiple concurrent writer threads hammer **all** nodes (leader and followers) and assert:

1. **Lineage Unity:** Every `200 OK` commit receipt echoes the exact `request_id` and the single cluster `lineage`.
2. **Unique LSN Assignment:** No two distinct `request_id`s are ever committed at the same `lsn`, and no `request_id` is ever assigned two different `lsn`s.
3. **UF Retry Contract:** Normal `POST /v1/append` writes only return `200 OK` or `503 Service Unavailable` — never `3xx` redirects, `4xx` non-leader errors, or `500`.
4. **Cross-Node Idempotency & Conflict Detection:** Replaying an acknowledged `(request_id, payload)` to another node returns `200 OK` with `deduplicated=true` and the identical `lsn`; replaying the same `request_id` with a mutated payload returns `409 Conflict`.
5. **Linearizable Read Monotonicity (`ReadIndex`):** Immediately after a write is acknowledged with `200 OK`, `GET /v1/entity` on another node returns either `503` (quorum loss) or `200 OK` with `lsn >= ack_lsn` and the exact payload — never `404` or a stale LSN.
6. **Convergence & Byte-for-Byte Digest Parity:** After healing all faults, every node converges to identical `(records, last_lsn, blake2b_256)` on `GET /v1/verify`, and every acknowledged key reads back with exact payload, `lsn`, and `request_id`.

## Running Locally Against a 5-Node Cluster

Start five `recollectd` nodes with `--raft-fault-api` (sharing `--raft-lineage` and `--raft-peers`):

```sh
PEERS="1@127.0.0.1:7521,2@127.0.0.1:7522,3@127.0.0.1:7523,4@127.0.0.1:7524,5@127.0.0.1:7525"
for i in 1 2 3 4 5; do
  dune exec bin/recollectd.exe -- \
    --host 127.0.0.1 --port $((7420 + i)) \
    --dir "/tmp/ufs-adv/node-$i" --stream stress --max-segment-bytes 512 \
    --raft-id "$i" --raft-port $((7520 + i)) \
    --raft-lineage ufs-local-adv-01 --raft-peers "$PEERS" \
    --raft-compact-after 16 --raft-fault-api &
done
```

Run the adversary against all five HTTP endpoints:

```sh
dune exec bin/raft_adversary.exe -- \
  --nodes 1@127.0.0.1:7421,2@127.0.0.1:7422,3@127.0.0.1:7423,4@127.0.0.1:7424,5@127.0.0.1:7425 \
  --rounds 40 --workers 4 --seed 42
```

To run the full automated integration suite (including the `403` `--raft-fault-api` safety gate, the 5-node adversary run, and live 5+1 membership evolution `add_learner` -> `add_voter` -> `SIGKILL` node 1 -> `remove_node` -> 5/5 digest parity):

```sh
dune exec test/test_raft_adversary.exe
```

## Running Against a Port-Forwarded Kubernetes Cluster

Because `raft_adversary` speaks plain HTTP to each node's `id@host:port`, you can target a staging Kubernetes StatefulSet deployed with `--raft-fault-api`:

```sh
for i in 0 1 2 3 4; do
  kubectl -n ufs-staging port-forward "pod/recollectd-$i" $((7421 + i)):7420 &
done

dune exec bin/raft_adversary.exe -- \
  --nodes 1@127.0.0.1:7421,2@127.0.0.1:7422,3@127.0.0.1:7423,4@127.0.0.1:7424,5@127.0.0.1:7425 \
  --rounds 60 --workers 6 --seed 1337
```
