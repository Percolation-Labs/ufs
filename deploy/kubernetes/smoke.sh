#!/bin/sh
# Run against an isolated installation. Requires kubectl, curl and jq.
set -eu
: "${KUBECONFIG:?Set the isolated kubeconfig path}"
context=${1:?Usage: smoke.sh CONTEXT [LOCAL_PORT]}
port=${2:-17420}
forward_log=$(mktemp /tmp/recollect-forward.XXXXXX)
k() { kubectl --context "$context" -n recollect "$@"; }
forward() {
  kubectl --context "$context" -n recollect port-forward service/recollect "$port:7420" > "$forward_log" 2>&1 &
  forward_pid=$!
  attempt=0
  until grep -q "Forwarding from 127.0.0.1:" "$forward_log"; do
    kill -0 "$forward_pid" 2>/dev/null || { cat "$forward_log"; exit 1; }
    attempt=$((attempt + 1))
    [ "$attempt" -lt 30 ] || exit 1
    sleep 1
  done
  kill -0 "$forward_pid"
  curl -fsS "http://127.0.0.1:$port/health" > /dev/null
}
trap 'rm -f "$forward_log"; [ -z "${forward_pid:-}" ] || kill "$forward_pid" 2>/dev/null || true' EXIT
k rollout status statefulset/recollect --timeout=180s
forward
request='{"request_id":"k8s-smoke-v1","schema":"uf.k8s:smoke@1","author":"k8s:smoke","entity_type":"install","key":"pod-restart","payload":"durable","commit_ts_ms":1,"valid_from_ms":1}'
url="http://127.0.0.1:$port"
lsn=$(curl -fsS -H 'Content-Type: application/json' -d "$request" "$url/v1/append" | jq -er '.lsn | select(. >= 1)')
before=$(curl -fsS "$url/v1/reconstruct?known_at=$lsn&valid_at=1" | jq -er '.canonical_hash | select(type == "string" and length > 0)')
kill "$forward_pid"
wait "$forward_pid" 2>/dev/null || true
k delete pod recollect-0 --wait=true
k rollout status statefulset/recollect --timeout=180s
forward
curl -fsS -H 'Content-Type: application/json' -d "$request" "$url/v1/append" | jq -e '.deduplicated == true' > /dev/null
curl -fsS "$url/v1/entity?type=install&key=pod-restart" | jq -e '.payload == "durable"' > /dev/null
after=$(curl -fsS "$url/v1/reconstruct?known_at=$lsn&valid_at=1" | jq -er '.canonical_hash | select(type == "string" and length > 0)')
[ "$before" = "$after" ]
printf 'PASS: pod replacement preserves the record, retry identity and temporal view\n'
