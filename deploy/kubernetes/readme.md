# Recollect on Kubernetes

Recollect provides two Kubernetes deployment manifests under `deploy/kubernetes/`:

- **Single-node StatefulSet (`manifest.yaml`):** one store process with one
  persistent volume. Do not increase replicas on `manifest.yaml`: independent
  pods are not replicas of the same record history.
- **Five-node Raft StatefulSet (`raft-manifest.yaml`):** five `recollectd`
  voters (`UFS-RAFT-1`) with per-pod retained PVCs, a headless peer Service
  (`recollect-raft-peers`, `publishNotReadyAddresses: true`, port `7520`), a
  client ClusterIP Service (`recollect-raft`, port `7420`), a quorum-safe
  `PodDisruptionBudget` (`minAvailable: 3`), `podManagementPolicy: Parallel`,
  and failure-domain `podAntiAffinity`.

The default StorageClass must provision volumes supporting POSIX locking, atomic
rename, and `fsync`. Pod replacement retains data on its PVC; node loss, volume
loss, and cluster deletion require a separate backup/recovery plan.

Requirements for local `kind` recipes: Docker, `kind`, `kubectl`, `curl`, and
`jq`. Run from the repository root with a new cluster name and a dedicated
`KUBECONFIG`; never reuse an existing cluster.

For the guided walkthrough using the unified `recollect_raft` CLI (covering both
local 5-node topologies and `kind`, live `watch` observability, `/ready`,
OpenTelemetry OTLP metrics/traces, and running both smoke and adversarial chaos
suites), see
[How to test distributed Recollect](../../docs/testing-distributed-recollect.md).

## Single-node StatefulSet (local kind)

```sh
export KUBECONFIG=/tmp/recollect-kind.kubeconfig
cluster=recollect-demo
context=kind-$cluster
docker build -f deploy/kubernetes/dockerfile -t recollect:local .
kind create cluster --name "$cluster" --kubeconfig "$KUBECONFIG" \
  --config deploy/kubernetes/kind.yaml
kind load docker-image recollect:local --name "$cluster"
kubectl --context "$context" apply -f deploy/kubernetes/manifest.yaml
kubectl --context "$context" -n recollect rollout status statefulset/recollect
sh deploy/kubernetes/smoke.sh "$context"
kubectl --context "$context" -n recollect port-forward service/recollect 17420:7420
```

Open `http://127.0.0.1:17420/` for the query console. The smoke journey writes
one idempotent record with provenance (`schema`, `author`, `request_id`),
replaces `recollect-0`, and checks retry deduplication and temporal parity.
Stop port-forwarding before running the smoke script again on the same port.

## Five-node Raft StatefulSet (local kind)

`deploy/kubernetes/raft-kind.yaml` creates a multi-node `kind` cluster with one
`control-plane` node and three `worker` nodes labeled across zones (`az-a`,
`az-b`, `az-c`). Each pod derives its 1-based Raft voter ID from its StatefulSet
`HOSTNAME` via `--raft-id auto` (`recollect-raft-0` -> `1` ... `recollect-raft-4` -> `5`).

```sh
export KUBECONFIG=/tmp/recollect-raft-kind.kubeconfig
cluster=recollect-raft-demo
context=kind-$cluster
docker build -f deploy/kubernetes/dockerfile -t recollect:local .
kind create cluster --name "$cluster" --kubeconfig "$KUBECONFIG" \
  --config deploy/kubernetes/raft-kind.yaml
kind load docker-image recollect:local --name "$cluster"
kubectl --context "$context" apply -f deploy/kubernetes/raft-manifest.yaml
kubectl --context "$context" -n recollect rollout status statefulset/recollect-raft --timeout=240s
sh deploy/kubernetes/raft-smoke.sh "$context"
kubectl --context "$context" -n recollect port-forward service/recollect-raft 17420:7420
```

`raft-smoke.sh` verifies 5-voter leader election (`/v1/raft/status`), appends
durable records with provenance, checks retry deduplication and temporal
reconstruction, forces leadership transfer (`/v1/raft/transfer-leader`), deletes
the elected leader pod, waits for rollout recovery, and confirms identical
`/v1/verify` BLAKE2B-256 digests across all five pods.

## In-cluster chaos / adversary testing (`raft_adversary`)

`--raft-fault-api` is **disabled by default** in `raft-manifest.yaml` and must
not be enabled in production. To run `bin/raft_adversary.exe` against a test
`kind` cluster:

1. Patch `statefulset/recollect-raft` in the test cluster to append
   `"--raft-fault-api"` to the container `args` and wait for rollout.
2. Port-forward all five pods (`recollect-raft-0..4` -> `127.0.0.1:17421..17425`),
   or pass `RAFT_ADVERSARY_CMD` to `raft-smoke.sh`, which opens per-pod
   port-forwards and exports `RAFT_NODES` (`1@127.0.0.1:17421,...,5@127.0.0.1:17425`):

```sh
RAFT_ADVERSARY_CMD='./_build/default/bin/raft_adversary.exe --nodes "$RAFT_NODES" --rounds 40 --workers 4' \
  sh deploy/kubernetes/raft-smoke.sh "$context"
```

## An existing Kubernetes cluster

Build and push the image to your registry, replace `recollect:local` with that
immutable image reference, select an explicit context, and apply the manifest.
Set `storageClassName` in `volumeClaimTemplates` if the cluster has no suitable
default. Size volumes, memory limits, and startup probes for your retained
record history; recovery rebuilds in-memory indexes.

Both manifests bind `--host 0.0.0.0` inside the pod (ordinary CLI use defaults
to loopback). Services are internal and have no built-in authentication or TLS:
restrict both HTTP (`7420`) and Raft peer (`7520`) traffic with NetworkPolicies,
mTLS/service mesh, and an authenticated gateway before exposing the API outside
trusted workloads. Do not add a public LoadBalancer or Ingress without those
controls. Keep `minAvailable: 3` on `recollect-raft-pdb` to preserve quorum
during voluntary disruptions.

## Stop and remove

Scaling to zero stops processes while retaining PVCs:

```sh
kubectl --context "$context" -n recollect scale statefulset/recollect --replicas=0
# or for the 5-node Raft cluster:
kubectl --context "$context" -n recollect scale statefulset/recollect-raft --replicas=0
```

**Destructive cleanup warning:** deleting a pod or StatefulSet retains its
claims, whereas deleting the `recollect` namespace or its PVCs can permanently
delete underlying volumes. Deleting a `kind` cluster destroys all local cluster
data; export any needed records before running:

```sh
kind delete cluster --name "$cluster"
```

References: [kind image loading](https://kind.sigs.k8s.io/docs/user/quick-start/),
[StatefulSet storage](https://kubernetes.io/docs/concepts/workloads/controllers/statefulset/).
