#!/usr/bin/env python3
"""Off-Raft async /v1/replay embedding worker for Recollect vector predicates.

Tails committed frames from GET /v1/replay, extracts configured text fields
(default: summary,notes), computes embeddings via OpenAI/Ollama-compatible
/v1/embeddings OR an offline deterministic local-hash embedder, and pushes
derived batches to POST /v1/vectors with an explicit indexed_up_to_lsn cursor.
Zero external Python dependencies.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
import re
import time
import urllib.error
import urllib.parse
import urllib.request
from typing import Any

# Tiny synonym folding used ONLY by the offline local-hash demo embedder so
# local tests can exercise zero-keyword-overlap likeness queries without keys.
_LOCAL_CONCEPTS: dict[str, list[str]] = {
    "crypto_tls": ["tls", "ssl", "cert", "certificate", "certificates", "handshake", "cipher", "crypto", "x509", "rotation"],
    "latency_stall": ["latency", "stall", "stalls", "slow", "timeout", "reset", "resets", "spike", "degraded", "outage"],
    "payments_checkout": ["checkout", "payment", "payments", "cart", "order", "orders", "purchase", "gateway"],
    "cache_redis": ["cache", "redis", "eviction", "ttl", "memcache"],
    "billing_invoice": ["billing", "invoice", "settlement", "tax", "ledger"],
    "security_vuln": ["cve", "advisory", "vulnerability", "dos", "zero-day", "revoke", "waiver", "emergency", "upgrade"],
}
_WORD_TO_CONCEPTS: dict[str, list[str]] = {}
for _c, _words in _LOCAL_CONCEPTS.items():
    for _w in _words:
        _WORD_TO_CONCEPTS.setdefault(_w, []).append(_c)


def _hash_bucket(token: str, dims: int) -> tuple[int, float]:
    h = hashlib.blake2b(token.encode("utf-8"), digest_size=8).digest()
    val = int.from_bytes(h, "little")
    idx = val % dims
    sign = 1.0 if ((val >> 63) & 1) == 0 else -1.0
    return idx, sign


def embed_local_hash(text: str, dims: int = 256) -> list[float]:
    """Offline deterministic feature-hashing embedder (trigrams + concept buckets)."""
    vec = [0.0] * dims
    low = text.lower()
    words = re.findall(r"[a-z0-9_-]+", low)
    for w in words:
        idx, sign = _hash_bucket("w:" + w, dims)
        vec[idx] += 1.0 * sign
        for c in _WORD_TO_CONCEPTS.get(w, ()):
            for k in range(4):
                ci, cs = _hash_bucket(f"c:{c}:{k}", dims)
                vec[ci] += 2.2 * cs
        padded = f"<{w}>"
        for i in range(max(0, len(padded) - 2)):
            tri = padded[i : i + 3]
            ti, ts = _hash_bucket("t:" + tri, dims)
            vec[ti] += 0.35 * ts
    norm = math.sqrt(sum(x * x for x in vec))
    if norm <= 1e-12:
        vec[0] = 1.0
        return vec
    return [x / norm for x in vec]


def embed_openai(texts: list[str], model: str, dims: int, base_url: str, api_key: str) -> list[list[float]]:
    payload: dict[str, Any] = {"model": model, "input": texts}
    if dims > 0 and "text-embedding-3" in model:
        payload["dimensions"] = dims
    req = urllib.request.Request(
        f"{base_url.rstrip('/')}/embeddings",
        data=json.dumps(payload).encode("utf-8"),
        headers={"Content-Type": "application/json", "Authorization": f"Bearer {api_key}"},
        method="POST",
    )
    with urllib.request.urlopen(req, timeout=30) as resp:
        data = json.loads(resp.read().decode("utf-8"))
    items = sorted(data["data"], key=lambda x: x["index"])
    return [it["embedding"][:dims] if dims > 0 else it["embedding"] for it in items]


def embed_gemini(
    texts: list[str],
    model: str,
    dims: int,
    base_url: str,
    api_key: str,
    task_type: str = "RETRIEVAL_DOCUMENT",
) -> list[list[float]]:
    """Google Gemini batchEmbedContents (Matryoshka outputDimensionality + taskType)."""
    bare_model = model.removeprefix("models/")
    full_model = f"models/{bare_model}"
    out: list[list[float]] = []
    # Gemini batchEmbedContents accepts up to 100 requests per batch.
    for start in range(0, len(texts), 100):
        chunk = texts[start : start + 100]
        reqs = []
        for t in chunk:
            item: dict[str, Any] = {
                "model": full_model,
                "content": {"parts": [{"text": t}]},
                "taskType": task_type,
            }
            if dims > 0:
                item["outputDimensionality"] = dims
            reqs.append(item)
        req = urllib.request.Request(
            f"{base_url.rstrip('/')}/models/{urllib.parse.quote(bare_model, safe='')}:batchEmbedContents",
            data=json.dumps({"requests": reqs}).encode("utf-8"),
            headers={"Content-Type": "application/json", "x-goog-api-key": api_key},
            method="POST",
        )
        with urllib.request.urlopen(req, timeout=30) as resp:
            data = json.loads(resp.read().decode("utf-8"))
        for emb in data["embeddings"]:
            vals = emb["values"]
            # Normalize truncated Matryoshka vectors per Google Gemini guidance.
            norm = math.sqrt(sum(x * x for x in vals))
            out.append([x / norm for x in vals] if norm > 1e-12 else vals)
    return out


def embed_texts(
    texts: list[str],
    provider: str,
    model_id: str,
    dims: int,
    base_url: str | None = None,
    task_type: str = "RETRIEVAL_DOCUMENT",
) -> list[list[float]]:
    if not texts:
        return []
    if provider == "local-hash":
        return [embed_local_hash(t, dims=dims) for t in texts]
    if provider == "gemini":
        api_key = os.environ.get("GEMINI_API_KEY") or os.environ.get("GOOGLE_API_KEY") or ""
        if not api_key and not base_url:
            raise RuntimeError("GEMINI_API_KEY (or GOOGLE_API_KEY) is required for --provider gemini")
        url = base_url or os.environ.get("GEMINI_BASE_URL") or "https://generativelanguage.googleapis.com/v1beta"
        # Strip optional "@dims" namespace suffix when calling Google's model name.
        api_model = model_id.split("@", 1)[0]
        return embed_gemini(texts, model=api_model, dims=dims, base_url=url, api_key=api_key, task_type=task_type)
    if provider == "openai":
        api_key = os.environ.get("OPENAI_API_KEY", "local-no-key")
        url = base_url or os.environ.get("OPENAI_BASE_URL") or "https://api.openai.com/v1"
        api_model = model_id.split("@", 1)[0]
        return embed_openai(texts, model=api_model, dims=dims, base_url=url, api_key=api_key)
    raise ValueError(f"Unsupported embedding provider '{provider}' (use gemini, openai, or local-hash)")


def _http_json(url: str, path: str, token: str | None = None, payload: dict[str, Any] | None = None) -> dict[str, Any]:
    headers = {"Accept": "application/json"}
    if token:
        headers["Authorization"] = f"Bearer {token}"
    data = None
    meth = "GET"
    if payload is not None:
        meth = "POST"
        data = json.dumps(payload).encode("utf-8")
        headers["Content-Type"] = "application/json"
    req = urllib.request.Request(f"{url.rstrip('/')}{path}", data=data, headers=headers, method=meth)
    with urllib.request.urlopen(req, timeout=20) as resp:
        return json.loads(resp.read().decode("utf-8"))


def sync_once(
    url: str,
    fields: list[str],
    provider: str = "local-hash",
    model_id: str = "local-hash@256",
    dims: int = 256,
    base_url: str | None = None,
    token: str | None = None,
    batch_limit: int = 500,
) -> dict[str, Any]:
    vec_info = _http_json(url, "/v1/vectors", token=token)
    cursor = 0
    for sp in vec_info.get("spaces") or []:
        if sp.get("model_id") == model_id:
            cursor = int(sp.get("indexed_up_to_lsn", 0))
            break

    total_replayed = 0
    total_indexed = 0
    last_res: dict[str, Any] = {"model_id": model_id, "dims": dims, "indexed_up_to_lsn": cursor}
    while True:
        rep = _http_json(url, f"/v1/replay?after_lsn={cursor}&limit={batch_limit}", token=token)
        frames = rep.get("frames") or []
        if not frames:
            break
        pending: list[tuple[dict[str, Any], str, str]] = []
        max_lsn = cursor
        for f in frames:
            lsn = int(f["lsn"])
            if lsn > max_lsn:
                max_lsn = lsn
            if f.get("kind") != "live":
                continue
            raw_payload = f.get("payload", "")
            try:
                obj = json.loads(raw_payload)
            except Exception:
                obj = None
            if isinstance(obj, dict):
                for field in fields:
                    val = obj.get(field)
                    if isinstance(val, str) and val.strip():
                        pending.append((f, field, f"{f.get('entity_type', '')} {f.get('key', '')}: {val}"))
            elif isinstance(raw_payload, str) and raw_payload.strip():
                pending.append((f, "payload", f"{f.get('entity_type', '')} {f.get('key', '')}: {raw_payload}"))

        vecs = embed_texts([t for _, _, t in pending], provider=provider, model_id=model_id, dims=dims, base_url=base_url)
        entries = [
            {
                "stream": f["stream"],
                "entity_type": f["entity_type"],
                "key": f["key"],
                "rev": int(f["rev"]),
                "lsn": int(f["lsn"]),
                "field": field,
                "vector": vec,
            }
            for (f, field, _), vec in zip(pending, vecs)
        ]
        last_res = _http_json(
            url,
            "/v1/vectors",
            token=token,
            payload={"model_id": model_id, "dims": dims, "indexed_up_to_lsn": max_lsn, "entries": entries},
        )
        total_replayed += len(frames)
        total_indexed += len(entries)
        if max_lsn <= cursor or len(frames) < batch_limit:
            cursor = max_lsn
            break
        cursor = max_lsn
    last_res["replayed"] = total_replayed
    last_res["indexed"] = total_indexed
    return last_res


def main() -> int:
    ap = argparse.ArgumentParser(description="Off-Raft async /v1/replay embedding worker for Recollect")
    ap.add_argument("--url", default="http://127.0.0.1:7420")
    ap.add_argument("--fields", default="summary,notes", help="Comma-separated JSON text fields to embed")
    ap.add_argument("--provider", choices=["gemini", "openai", "local-hash"], default="local-hash")
    ap.add_argument("--model", default=None, help="Embedding model ID (default: gemini-embedding-001@768 for gemini, text-embedding-3-small@256 for openai, local-hash@256 for local-hash)")
    ap.add_argument("--dims", type=int, default=None, help="Output dimensionality (Matryoshka truncation supported on gemini & openai)")
    ap.add_argument("--base-url", default=None)
    ap.add_argument("--once", action="store_true", help="Run one sync pass and exit")
    ap.add_argument("--poll-seconds", type=float, default=1.0)
    args = ap.parse_args()

    default_dims = {"gemini": 768, "openai": 256, "local-hash": 256}[args.provider]
    dims = args.dims or default_dims
    default_models = {
        "gemini": f"gemini-embedding-001@{dims}",
        "openai": f"text-embedding-3-small@{dims}",
        "local-hash": f"local-hash@{dims}",
    }
    model_id = args.model or default_models[args.provider]
    token = os.environ.get("RECOLLECT_TOKEN") or os.environ.get("UF_RECOLLECT_TOKEN") or os.environ.get("UF_TOKEN")
    fields = [f.strip() for f in args.fields.split(",") if f.strip()]
    while True:
        res = sync_once(
            url=args.url,
            fields=fields,
            provider=args.provider,
            model_id=model_id,
            dims=dims,
            base_url=args.base_url,
            token=token,
        )
        print(json.dumps(res), flush=True)
        if args.once:
            return 0
        time.sleep(args.poll_seconds)


if __name__ == "__main__":
    raise SystemExit(main())
