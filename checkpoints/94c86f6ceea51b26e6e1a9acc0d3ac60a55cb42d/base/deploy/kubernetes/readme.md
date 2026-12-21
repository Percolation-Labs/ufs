# Recollect on Kubernetes

Run one store process with one persistent volume. Do not increase replicas:
independent pods are not replicas of the same record history. Pod replacement
retains data on its PVC; node loss, volume loss and cluster deletion require a
separate backup/recovery plan. The default StorageClass must provision volumes
supporting POSIX locking, atomic rename and fsync.

## Local kind installation

Requirements: Docker, kind, kubectl; curl and jq for the smoke journey. Run from
the repository root. Choose a new cluster name and a dedicated kubeconfig; never
reuse an existing cluster for this recipe.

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

Open http://127.0.0.1:17420/ for the query console. The smoke journey writes one
idempotent record and replaces the pod, then checks its retry and temporal view.
Stop port-forwarding before running the smoke journey again on the same port.

## An existing Kubernetes cluster

Build and push the image to your registry, replace `recollect:local` in the
manifest with that immutable image reference, select an explicit context, and
apply the manifest. Set `storageClassName` in the claim template if the cluster
has no suitable default. Size the volume, memory limit and startup window for
your retained record history; recovery rebuilds in-memory indexes.

The container uses `--host 0.0.0.0`; ordinary CLI use defaults to loopback.
The service is internal. The API has no authentication or TLS: restrict access
to trusted workloads using your cluster's network policy and an authenticated
gateway before exposing it outside that boundary. Do not add a public LoadBalancer
or Ingress without those controls.

## Stop and remove

Scaling to zero stops the process and retains its PVC:

```sh
kubectl --context "$context" -n recollect scale statefulset/recollect --replicas=0
```

Deleting a pod or StatefulSet retains its claim. Deleting the namespace/PVC can
delete its underlying volume. Deleting a kind cluster destroys its local data;
export anything needed before explicitly removing your test cluster:

```sh
kind delete cluster --name "$cluster"
```

References: [kind image loading](https://kind.sigs.k8s.io/docs/user/quick-start/),
[StatefulSet storage](https://kubernetes.io/docs/concepts/workloads/controllers/statefulset/).
