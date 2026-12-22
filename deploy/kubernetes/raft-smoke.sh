#!/bin/sh
# Run against an isolated 5-node Raft installation. Requires kubectl, curl and jq.
# To run bin/raft_adversary.exe against the cluster, set RAFT_ADVERSARY_CMD (after
# enabling --raft-fault-api in a test cluster); per-pod id@host:port specs are
# exported in RAFT_NODES on consecutive ports starting at LOCAL_PORT+1.
set -eu
: "${KUBECONFIG:?Set the isolated kubeconfig path}"
context=${1:?Usage: raft-smoke.sh CONTEXT [LOCAL_PORT]}
port=${2:-17420}

forward_log=$(mktemp /tmp/recollect-raft-forward.XXXXXX)
resp_file=$(mktemp /tmp/recollect-raft-resp.XXXXXX)
forward_pid=""
adv_pids=""

k() { kubectl --context "$context" -n recollect "$@"; }

stop_forward() {
  if [ -n "$forward_pid" ]; then
    kill "$forward_pid" 2>/dev/null || true
    wait "$forward_pid" 2>/dev/null || true
    forward_pid=""
  fi
}

cleanup() {
  stop_forward
  for pid in $adv_pids; do
    kill "$pid" 2>/dev/null || true
    wait "$pid" 2>/dev/null || true
  done
  rm -f "$forward_log" "$resp_file"
}
trap cleanup EXIT

forward_target() {
  target=$1
  lport=$2
  stop_forward
  : > "$forward_log"
  kubectl --context "$context" -n recollect port-forward "$target" "$lport:7420" > "$forward_log" 2>&1 &
  forward_pid=$!
  attempt=0
  until grep -q "Forwarding from 127.0.0.1:" "$forward_log"; do
    kill -0 "$forward_pid" 2>/dev/null || { cat "$forward_log" >&2; exit 1; }
    attempt=$((attempt + 1))
    [ "$attempt" -lt 30 ] || { cat "$forward_log" >&2; exit 1; }
    sleep 1
  done
  kill -0 "$forward_pid"
  curl -fsS "http://127.0.0.1:$lport/health" > /dev/null
}

http_retry() {
  meth=$1
  req_url=$2
  body=${3:-}
  attempt=0
  while [ "$attempt" -lt 30 ]; do
    if [ "$meth" = "POST" ]; then
      code=$(curl -sS -o "$resp_file" -w '%{http_code}' -H 'Content-Type: application/json' -d "$body" "$req_url" || printf '000')
    else
      code=$(curl -sS -o "$resp_file" -w '%{http_code}' "$req_url" || printf '000')
    fi
    if [ "$code" = "200" ]; then
      cat "$resp_file"
      return 0
    fi
    if [ "$code" != "503" ] && [ "$code" != "000" ]; then
      printf 'HTTP %s on %s %s: %s\n' "$code" "$meth" "$req_url" "$(cat "$resp_file")" >&2
      return 1
    fi
    attempt=$((attempt + 1))
    sleep 1
  done
  printf 'Timed out retrying %s %s (last HTTP %s)\n' "$meth" "$req_url" "$code" >&2
  return 1
}

wait_leader() {
  base_url=$1
  attempt=0
  while [ "$attempt" -lt 40 ]; do
    if status_json=$(curl -fsS "$base_url/v1/raft/status" 2>/dev/null); then
      leader=$(printf '%s' "$status_json" | jq -r '.leader // 0')
      voters=$(printf '%s' "$status_json" | jq -r '(.voters // []) | length')
      if [ "$leader" -ge 1 ] 2>/dev/null && [ "$voters" -eq 5 ] 2>/dev/null; then
        printf '%s' "$leader"
        return 0
      fi
    fi
    attempt=$((attempt + 1))
    sleep 1
  done
  printf 'Timed out waiting for 5-voter Raft leader election\n' >&2
  return 1
}

url="http://127.0.0.1:$port"

k rollout status statefulset/recollect-raft --timeout=240s
forward_target service/recollect-raft "$port"
leader_id=$(wait_leader "$url")

req1='{"request_id":"k8s-raft-smoke-1","schema":"uf.k8s:smoke@1","author":"k8s:raft-smoke","entity_type":"install","key":"raft-quorum","payload":"durable-v1","commit_ts_ms":1,"valid_from_ms":1}'
req2='{"request_id":"k8s-raft-smoke-2","schema":"uf.k8s:smoke@1","author":"k8s:raft-smoke","entity_type":"install","key":"raft-transfer","payload":"durable-v2","commit_ts_ms":2,"valid_from_ms":2}'

lsn1=$(http_retry POST "$url/v1/append" "$req1" | jq -er '.lsn | select(. >= 1)')
lsn2=$(http_retry POST "$url/v1/append" "$req2" | jq -er '.lsn | select(. >= 1)')
[ "$lsn2" -gt "$lsn1" ]
http_retry POST "$url/v1/append" "$req1" | jq -e '.deduplicated == true' > /dev/null
before=$(http_retry GET "$url/v1/reconstruct?known_at=$lsn2&valid_at=2" | jq -er '.canonical_hash | select(type == "string" and length > 0)')

target_id=$(( (leader_id % 5) + 1 ))
leader_pod="recollect-raft-$((leader_id - 1))"
forward_target "pod/$leader_pod" "$port"
http_retry POST "$url/v1/raft/transfer-leader" "{\"target_id\":$target_id}" > /dev/null

target_pod="recollect-raft-$((target_id - 1))"
forward_target "pod/$target_pod" "$port"
attempt=0
while [ "$attempt" -lt 30 ]; do
  cur_leader=$(wait_leader "$url")
  if [ "$cur_leader" -eq "$target_id" ]; then
    break
  fi
  attempt=$((attempt + 1))
  sleep 1
done
[ "$cur_leader" -eq "$target_id" ]

stop_forward
k delete pod "$target_pod" --wait=true
k rollout status statefulset/recollect-raft --timeout=240s

forward_target service/recollect-raft "$port"
wait_leader "$url" > /dev/null
http_retry POST "$url/v1/append" "$req1" | jq -e '.deduplicated == true' > /dev/null
http_retry GET "$url/v1/entity?type=install&key=raft-quorum" | jq -e '.payload == "durable-v1"' > /dev/null
after=$(http_retry GET "$url/v1/reconstruct?known_at=$lsn2&valid_at=2" | jq -er '.canonical_hash | select(type == "string" and length > 0)')
[ "$before" = "$after" ]

expected_verify=""
for ordinal in 0 1 2 3 4; do
  forward_target "pod/recollect-raft-$ordinal" "$port"
  attempt=0
  pod_verify=""
  while [ "$attempt" -lt 30 ]; do
    vjson=$(http_retry GET "$url/v1/verify")
    vlsn=$(printf '%s' "$vjson" | jq -er '.last_lsn')
    if [ "$vlsn" -ge "$lsn2" ]; then
      pod_verify=$(printf '%s' "$vjson" | jq -er '"\(.records):\(.last_lsn):\(.blake2b_256)"')
      break
    fi
    attempt=$((attempt + 1))
    sleep 1
  done
  [ -n "$pod_verify" ]
  if [ -z "$expected_verify" ]; then
    expected_verify=$pod_verify
  else
    [ "$pod_verify" = "$expected_verify" ]
  fi
done
stop_forward

if [ -n "${RAFT_ADVERSARY_CMD:-}" ]; then
  nodes=""
  for ordinal in 0 1 2 3 4; do
    node_id=$((ordinal + 1))
    pport=$((port + node_id))
    kubectl --context "$context" -n recollect port-forward "pod/recollect-raft-$ordinal" "$pport:7420" > /dev/null 2>&1 &
    adv_pids="$adv_pids $!"
    spec="${node_id}@127.0.0.1:${pport}"
    if [ -z "$nodes" ]; then nodes=$spec; else nodes="$nodes,$spec"; fi
  done
  for ordinal in 0 1 2 3 4; do
    pport=$((port + ordinal + 1))
    attempt=0
    until curl -fsS "http://127.0.0.1:$pport/health" > /dev/null 2>&1; do
      attempt=$((attempt + 1))
      [ "$attempt" -lt 30 ] || exit 1
      sleep 1
    done
  done
  RAFT_NODES="$nodes" sh -c "$RAFT_ADVERSARY_CMD"
fi

printf 'PASS: 5-node Raft preserves records, retry identity, temporal view and BLAKE2B-256 parity (%s)\n' "$expected_verify"
