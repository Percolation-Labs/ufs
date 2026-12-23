#!/usr/bin/env python3
"""Zero-projection LLM frontier policy & stdio MCP server over Recollect HTTP.

Exposes Recollect's 5 iterated-walk HTTP primitives with zero external packages:
  1. recollect_catalog  -> GET /v1/catalog
  2. recollect_index    -> GET /v1/index  (bitemporal scalar field & keyword q=)
  3. recollect_expand   -> GET /v1/graph  (bidirectional lazy 1-hop node expand)
  4. recollect_entity   -> GET /v1/entity (selective witness hydration)
  5. recollect_history  -> GET /v1/history (known_at-bounded revision chain)

Modes:
  --mode llm   Run a real LLM (OpenAI/Ollama-compatible, Anthropic, or Gemini)
               as the frontier policy pi with verified witnesses & hard budget.
  --mode mcp   Run as a stdio JSON-RPC 2.0 MCP server for Claude/Codex/AGY.
"""

from __future__ import annotations

import argparse
import json
import os
import sys
import urllib.error
import urllib.parse
import urllib.request
from typing import Any
from pathlib import Path

try:
    import embed_worker
except ImportError:
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    import embed_worker

SYSTEM_PROMPT = """You are an iterated graph-walking investigator over Recollect, a bitemporal append-only store.
You have NO SQL or pre-projected tables; you navigate raw heterogeneous records using narrow HTTP tools.

Follow Percolate's "Queries That Find Their Way" discipline:
1. ORIENT first with `recollect_catalog` to discover entity types, scalar fields, and typed edge triples at (known_at, valid_at).
2. PROBE with `recollect_index` (using `q` keywords or exact `field`/`value`) to get lightweight seed nodes and degrees.
3. EXPAND lazily one hop at a time with `recollect_expand(direction="both", depth=1, include_payload=false)`.
   - Keep track of an unexplored frontier; backtrack when a branch goes cold.
   - If `ref_observations` flags a target as `retracted`, prune that branch, record it in `retracted_leads`, and backtrack.
   - Never confuse `found=false` (absent entity) with `found=true, edges=[]` (isolated entity).
4. HYDRATE selectively with `recollect_entity` (and `recollect_history` when supersession/revisions matter) for the exact nodes needed to verify the answer.
5. FINISH by calling `recollect_finish` with:
   - `status`: `"COMPLETE"` (proven witness), `"ABSENT_IN_SCOPE"` (closed search found no match), or `"INCOMPLETE"` (insufficient evidence/budget).
   - `witness`: list of `{entity_type, key, rev, lsn, role}` using ONLY exact `(rev, lsn)` values you observed from Recollect tools. Never invent IDs or revisions.
"""

RECOLLECT_TOOLS: list[dict[str, Any]] = [
    {
        "name": "recollect_catalog",
        "description": "Orient on the graph at (known_at, valid_at): returns entity types, observed scalar payload fields, typed edge triples, node/edge counts, and snapshot hash.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "known_at": {"type": "integer", "description": "Optional knowledge-cutoff LSN."},
                "valid_at": {"type": "integer", "description": "Optional valid-time timestamp (ms)."},
            },
        },
    },
    {
        "name": "recollect_index",
        "description": "Entry probe over Recollect: match keyword tokens (q) and/or any top-level JSON scalar field (field + value), optionally filtered by entity_type, returning lightweight node envelopes with in/out degrees and truncated flag.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "q": {"type": "string", "description": "Case-insensitive space-separated keyword tokens matched against type, key, and payload."},
                "field": {"type": "string", "description": "Exact scalar payload field name (must be paired with value)."},
                "value": {"type": "string", "description": "Exact scalar value for field."},
                "entity_type": {"type": "string", "description": "Optional entity_type filter."},
                "known_at": {"type": "integer"},
                "valid_at": {"type": "integer"},
                "limit": {"type": "integer", "description": "Max matches (default 25)."},
                "include_payload": {"type": "boolean", "description": "Include full payload instead of preview only (default false)."},
            },
        },
    },
    {
        "name": "recollect_similar",
        "description": "Vector similarity entry probe (POST /v1/index/search): find semantically similar live nodes at (known_at, valid_at) using an embedded query (or hybrid RRF with q) plus optional exact field/entity_type pre-filters. Reports indexed_up_to_lsn and unindexed_tail_count.",
        "inputSchema": {
            "type": "object",
            "required": ["text"],
            "properties": {
                "text": {"type": "string", "description": "Natural-language concept to embed and match against indexed vector fields."},
                "q": {"type": "string", "description": "Optional keyword tokens for hybrid RRF fusion."},
                "entity_type": {"type": "string"},
                "field": {"type": "string"},
                "value": {"type": "string"},
                "vector_field": {"type": "string"},
                "model_id": {"type": "string", "description": "Embedding model namespace (default local-hash@256)."},
                "k": {"type": "integer", "description": "Top-k seeds to return (default 8)."},
                "known_at": {"type": "integer"},
                "valid_at": {"type": "integer"},
            },
        },
    },
    {
        "name": "recollect_expand",
        "description": "Lazy node expansion from (entity_type, key) at (known_at, valid_at). Returns found status, seed summary, neighbor summaries with in/out degrees and payload previews, edges, and subgraph-scoped ref_observations (Changed/Retracted).",
        "inputSchema": {
            "type": "object",
            "required": ["entity_type", "key"],
            "properties": {
                "entity_type": {"type": "string"},
                "key": {"type": "string"},
                "direction": {"type": "string", "enum": ["out", "in", "both"], "description": "Traversal direction (default both)."},
                "depth": {"type": "integer", "description": "Hop depth (default 1 for iterative walking)."},
                "edge_kind": {"type": "string", "description": "Optional comma-separated edge kinds to follow."},
                "limit": {"type": "integer", "description": "Optional edge cap."},
                "known_at": {"type": "integer"},
                "valid_at": {"type": "integer"},
                "include_payload": {"type": "boolean", "description": "Hydrate full payloads (default false)."},
            },
        },
    },
    {
        "name": "recollect_entity",
        "description": "Hydrate one entity's full payload, provenance, and refs at (known_at, valid_at).",
        "inputSchema": {
            "type": "object",
            "required": ["entity_type", "key"],
            "properties": {
                "entity_type": {"type": "string"},
                "key": {"type": "string"},
                "known_at": {"type": "integer"},
                "valid_at": {"type": "integer"},
            },
        },
    },
    {
        "name": "recollect_history",
        "description": "Inspect revision history of one entity up to known_at (prevents future-revision leakage).",
        "inputSchema": {
            "type": "object",
            "required": ["entity_type", "key"],
            "properties": {
                "entity_type": {"type": "string"},
                "key": {"type": "string"},
                "known_at": {"type": "integer"},
                "limit": {"type": "integer"},
            },
        },
    },
]

FINISH_TOOL: dict[str, Any] = {
    "name": "recollect_finish",
    "description": "Submit the final verified verdict once evidence is gathered or closed.",
    "inputSchema": {
        "type": "object",
        "required": ["status", "summary", "witness"],
        "properties": {
            "status": {"type": "string", "enum": ["COMPLETE", "ABSENT_IN_SCOPE", "INCOMPLETE"]},
            "summary": {"type": "string"},
            "witness": {
                "type": "array",
                "items": {
                    "type": "object",
                    "required": ["entity_type", "key", "rev", "lsn", "role"],
                    "properties": {
                        "entity_type": {"type": "string"},
                        "key": {"type": "string"},
                        "rev": {"type": "integer"},
                        "lsn": {"type": "integer"},
                        "role": {"type": "string"},
                    },
                },
            },
            "retracted_leads": {
                "type": "array",
                "items": {"type": "string", "description": "Retracted nodes pruned during the walk, formatted as type:key."},
            },
            "remaining_frontier": {
                "type": "array",
                "items": {"type": "string", "description": "Unexplored nodes remaining if status is INCOMPLETE."},
            },
        },
    },
}


def env_token() -> str | None:
    for k in ("RECOLLECT_TOKEN", "UF_RECOLLECT_TOKEN", "UF_TOKEN"):
        v = os.environ.get(k, "").strip()
        if v:
            return v
    return None


class RecollectClient:
    def __init__(
        self,
        url: str,
        token: str | None = None,
        default_known_at: int | None = None,
        default_valid_at: int | None = None,
        embed_provider: str | None = None,
        embed_model: str | None = None,
        embed_dims: int | None = None,
        embed_base_url: str | None = None,
    ) -> None:
        self.url = url.rstrip("/")
        self.token = token
        self.default_known_at = default_known_at
        self.default_valid_at = default_valid_at
        self.embed_provider = embed_provider
        self.embed_model = embed_model
        self.embed_dims = embed_dims
        self.embed_base_url = embed_base_url
        self.observed_nodes: dict[tuple[str, str], tuple[int, int]] = {}
        self.expanded_nodes: set[tuple[str, str]] = set()
        self.observed_retracted: set[str] = set()
        self.snapshot_hash: str = ""
        self.http_calls: int = 0

    def _get(self, path: str, params: dict[str, Any]) -> tuple[int, dict[str, Any]]:
        clean = {k: str(v) for k, v in params.items() if v is not None and str(v) != ""}
        qs = urllib.parse.urlencode(clean)
        full_url = f"{self.url}{path}" + (f"?{qs}" if qs else "")
        headers = {"Accept": "application/json"}
        if self.token:
            headers["Authorization"] = f"Bearer {self.token}"
        req = urllib.request.Request(full_url, headers=headers, method="GET")
        self.http_calls += 1
        try:
            with urllib.request.urlopen(req, timeout=15) as resp:
                return resp.status, json.loads(resp.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            body = e.read().decode("utf-8", errors="replace")
            try:
                return e.code, json.loads(body)
            except json.JSONDecodeError:
                return e.code, {"error": body, "status": e.code}

    def _post(self, path: str, payload: dict[str, Any]) -> tuple[int, dict[str, Any]]:
        full_url = f"{self.url}{path}"
        headers = {"Accept": "application/json", "Content-Type": "application/json"}
        if self.token:
            headers["Authorization"] = f"Bearer {self.token}"
        req = urllib.request.Request(
            full_url, data=json.dumps(payload).encode("utf-8"), headers=headers, method="POST"
        )
        self.http_calls += 1
        try:
            with urllib.request.urlopen(req, timeout=15) as resp:
                return resp.status, json.loads(resp.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            body = e.read().decode("utf-8", errors="replace")
            try:
                return e.code, json.loads(body)
            except json.JSONDecodeError:
                return e.code, {"error": body, "status": e.code}

    def _record_node(self, obj: dict[str, Any]) -> None:
        et = obj.get("entity_type")
        key = obj.get("key")
        rev = obj.get("rev")
        lsn = obj.get("lsn")
        if isinstance(et, str) and isinstance(key, str) and isinstance(rev, int) and isinstance(lsn, int):
            self.observed_nodes[(et, key)] = (rev, lsn)

    def _record_observations(self, data: dict[str, Any]) -> None:
        h = data.get("canonical_hash")
        if isinstance(h, str) and h:
            self.snapshot_hash = h
        for obs in data.get("ref_observations") or []:
            if isinstance(obs, dict) and obs.get("status") == "retracted":
                self.observed_retracted.add(f"{obs.get('target_type')}:{obs.get('target_key')}")

    def _temporal(self, args: dict[str, Any], include_valid: bool = True) -> dict[str, Any]:
        out: dict[str, Any] = {}
        k = args.get("known_at", self.default_known_at)
        if k is not None:
            out["known_at"] = k
        if include_valid:
            v = args.get("valid_at", self.default_valid_at)
            if v is not None:
                out["valid_at"] = v
        return out

    def call_tool(self, name: str, args: dict[str, Any]) -> tuple[bool, dict[str, Any]]:
        if name == "recollect_catalog":
            code, data = self._get("/v1/catalog", self._temporal(args))
            self._record_observations(data)
            return code == 200, data

        if name == "recollect_index":
            params = self._temporal(args)
            if args.get("q"):
                params["q"] = args["q"]
            if args.get("field"):
                params["field"] = args["field"]
            if args.get("value"):
                params["value"] = args["value"]
            if args.get("entity_type"):
                params["type"] = args["entity_type"]
            if args.get("limit") is not None:
                params["limit"] = args["limit"]
            if args.get("include_payload"):
                params["include_payload"] = "true"
            code, data = self._get("/v1/index", params)
            self._record_observations(data)
            for m in data.get("matches") or data.get("frames") or []:
                if isinstance(m, dict):
                    self._record_node(m)
            return code == 200, data

        if name == "recollect_similar":
            text = args.get("text")
            if not text:
                return False, {"error": "text is required"}
            model_id = args.get("model_id") or self.embed_model or "local-hash@256"
            dims = int(args.get("dims") or self.embed_dims or (int(model_id.split("@")[1]) if "@" in model_id and model_id.split("@")[1].isdigit() else 256))
            provider = self.embed_provider
            if not provider:
                if model_id.startswith("local-hash"):
                    provider = "local-hash"
                elif "gemini" in model_id or model_id.startswith("text-embedding-004"):
                    provider = "gemini"
                else:
                    provider = "openai"
            vec = embed_worker.embed_texts(
                [text],
                provider=provider,
                model_id=model_id,
                dims=dims,
                base_url=self.embed_base_url,
                task_type="RETRIEVAL_QUERY",
            )[0]
            body: dict[str, Any] = {
                **self._temporal(args),
                "model_id": model_id,
                "vector": vec,
                "k": int(args.get("k", 8)),
            }
            for opt_k in ("q", "entity_type", "field", "value", "vector_field"):
                if args.get(opt_k):
                    body[opt_k] = args[opt_k]
            code, data = self._post("/v1/index/search", body)
            self._record_observations(data)
            for m in data.get("matches") or []:
                if isinstance(m, dict):
                    self._record_node(m)
            return code == 200, data

        if name == "recollect_expand":
            et = args.get("entity_type")
            key = args.get("key")
            if not et or not key:
                return False, {"error": "entity_type and key are required"}
            params = self._temporal(args)
            params["type"] = et
            params["key"] = key
            params["direction"] = args.get("direction", "both")
            params["depth"] = args.get("depth", 1)
            if args.get("edge_kind"):
                params["edge_kind"] = args["edge_kind"]
            if args.get("limit") is not None:
                params["limit"] = args["limit"]
            if args.get("include_payload"):
                params["include_payload"] = "true"
            code, data = self._get("/v1/graph", params)
            self._record_observations(data)
            self.expanded_nodes.add((et, key))
            if isinstance(data.get("seed"), dict):
                self._record_node(data["seed"])
            for n in data.get("nodes") or []:
                if isinstance(n, dict):
                    self._record_node(n)
            return code == 200, data

        if name == "recollect_entity":
            et = args.get("entity_type")
            key = args.get("key")
            if not et or not key:
                return False, {"error": "entity_type and key are required"}
            params = self._temporal(args)
            params["type"] = et
            params["key"] = key
            code, data = self._get("/v1/entity", params)
            row = data.get("row") if isinstance(data.get("row"), dict) else data
            if isinstance(row, dict):
                self._record_node(row)
            return code in (200, 404), data

        if name == "recollect_history":
            et = args.get("entity_type")
            key = args.get("key")
            if not et or not key:
                return False, {"error": "entity_type and key are required"}
            params = self._temporal(args, include_valid=False)
            params["type"] = et
            params["key"] = key
            if args.get("limit") is not None:
                params["limit"] = args["limit"]
            code, data = self._get("/v1/history", params)
            for rev in data.get("revisions") or []:
                if isinstance(rev, dict):
                    self._record_node(rev)
            return code == 200, data

        return False, {"error": f"unknown tool '{name}'"}

    def verify_witness(self, witness: list[dict[str, Any]]) -> list[str]:
        errors: list[str] = []
        for item in witness:
            et = item.get("entity_type")
            key = item.get("key")
            rev = item.get("rev")
            lsn = item.get("lsn")
            seen = self.observed_nodes.get((et, key))
            if seen is None:
                errors.append(f"{et}:{key} was never observed from Recollect (call recollect_entity first)")
            elif seen != (rev, lsn):
                errors.append(
                    f"{et}:{key} claimed rev={rev} lsn={lsn}, but Recollect returned rev={seen[0]} lsn={seen[1]}"
                )
        return errors

    def remaining_frontier(self) -> list[str]:
        return sorted(
            f"{et}:{key}"
            for (et, key) in self.observed_nodes
            if (et, key) not in self.expanded_nodes and f"{et}:{key}" not in self.observed_retracted
        )


def _post_json(url: str, headers: dict[str, str], payload: dict[str, Any]) -> dict[str, Any]:
    data = json.dumps(payload).encode("utf-8")
    req = urllib.request.Request(url, data=data, headers=headers, method="POST")
    try:
        with urllib.request.urlopen(req, timeout=60) as resp:
            return json.loads(resp.read().decode("utf-8"))
    except urllib.error.HTTPError as e:
        body = e.read().decode("utf-8", errors="replace")
        raise RuntimeError(f"LLM HTTP {e.code}: {body}") from e


def detect_provider(explicit: str | None, base_url: str | None) -> tuple[str, str, str]:
    if explicit:
        p = explicit.lower()
    elif base_url or os.environ.get("OPENAI_API_KEY"):
        p = "openai"
    elif os.environ.get("ANTHROPIC_API_KEY"):
        p = "anthropic"
    elif os.environ.get("GEMINI_API_KEY") or os.environ.get("GOOGLE_API_KEY"):
        p = "gemini"
    else:
        raise RuntimeError(
            "No LLM credentials found. Set OPENAI_API_KEY, ANTHROPIC_API_KEY, GEMINI_API_KEY, "
            "or pass --provider openai --base-url http://127.0.0.1:11434/v1 for local Ollama."
        )
    if p == "openai":
        key = os.environ.get("OPENAI_API_KEY", "local-no-key")
        url = (base_url or os.environ.get("OPENAI_BASE_URL") or "https://api.openai.com/v1").rstrip("/")
        return p, key, url
    if p == "anthropic":
        key = os.environ.get("ANTHROPIC_API_KEY", "")
        url = (base_url or "https://api.anthropic.com/v1").rstrip("/")
        return p, key, url
    if p == "gemini":
        key = os.environ.get("GEMINI_API_KEY") or os.environ.get("GOOGLE_API_KEY") or ""
        url = (base_url or "https://generativelanguage.googleapis.com/v1beta").rstrip("/")
        return p, key, url
    raise RuntimeError(f"Unsupported provider '{p}' (use openai, anthropic, or gemini)")


def default_model(provider: str) -> str:
    return {"openai": "gpt-4o-mini", "anthropic": "claude-3-5-sonnet-latest", "gemini": "gemini-2.5-flash"}[provider]


def _llm_step(
    provider: str,
    api_key: str,
    base_url: str,
    model: str,
    messages: list[dict[str, Any]],
    tools: list[dict[str, Any]],
) -> tuple[str | None, list[dict[str, Any]], dict[str, Any]]:
    """Returns (assistant_text, tool_calls[{id, name, arguments}], raw_assistant_msg)."""
    if provider == "openai":
        oa_tools = [
            {
                "type": "function",
                "function": {
                    "name": t["name"],
                    "description": t["description"],
                    "parameters": t["inputSchema"],
                },
            }
            for t in tools
        ]
        headers = {"Content-Type": "application/json", "Authorization": f"Bearer {api_key}"}
        resp = _post_json(
            f"{base_url}/chat/completions",
            headers,
            {"model": model, "messages": messages, "tools": oa_tools, "tool_choice": "auto"},
        )
        msg = resp["choices"][0]["message"]
        calls = []
        for tc in msg.get("tool_calls") or []:
            raw_args = tc["function"].get("arguments", "{}")
            parsed_args = json.loads(raw_args) if isinstance(raw_args, str) else raw_args
            calls.append({"id": tc["id"], "name": tc["function"]["name"], "arguments": parsed_args})
        return msg.get("content"), calls, msg

    if provider == "anthropic":
        ant_tools = [
            {"name": t["name"], "description": t["description"], "input_schema": t["inputSchema"]}
            for t in tools
        ]
        sys_txt = "\n".join(m["content"] for m in messages if m["role"] == "system")
        conv = [m for m in messages if m["role"] != "system"]
        headers = {
            "Content-Type": "application/json",
            "x-api-key": api_key,
            "anthropic-version": "2023-06-01",
        }
        resp = _post_json(
            f"{base_url}/messages",
            headers,
            {"model": model, "max_tokens": 1024, "system": sys_txt, "messages": conv, "tools": ant_tools},
        )
        blocks = resp.get("content") or []
        texts = [b["text"] for b in blocks if b.get("type") == "text"]
        calls = [
            {"id": b["id"], "name": b["name"], "arguments": b.get("input") or {}}
            for b in blocks
            if b.get("type") == "tool_use"
        ]
        return ("\n".join(texts) or None), calls, {"role": "assistant", "content": blocks}

    # Gemini generateContent
    sys_txt = "\n".join(m["content"] for m in messages if m["role"] == "system")
    contents = [m for m in messages if m["role"] != "system"]
    decls = [
        {"name": t["name"], "description": t["description"], "parameters": t["inputSchema"]}
        for t in tools
    ]
    url = f"{base_url}/models/{model}:generateContent?key={urllib.parse.quote(api_key)}"
    resp = _post_json(
        url,
        {"Content-Type": "application/json"},
        {
            "systemInstruction": {"parts": [{"text": sys_txt}]},
            "contents": contents,
            "tools": [{"functionDeclarations": decls}],
        },
    )
    parts = resp["candidates"][0]["content"].get("parts") or []
    texts = [p["text"] for p in parts if "text" in p]
    calls = []
    for idx, p in enumerate(parts):
        if "functionCall" in p:
            fc = p["functionCall"]
            calls.append({"id": f"call_{idx}", "name": fc["name"], "arguments": fc.get("args") or {}})
    return ("\n".join(texts) or None), calls, {"role": "model", "parts": parts}


def run_llm_walk(
    client: RecollectClient,
    question: str,
    budget: int,
    provider: str | None = None,
    model: str | None = None,
    base_url: str | None = None,
    verbose: bool = True,
) -> dict[str, Any]:
    prov, api_key, url = detect_provider(provider, base_url)
    mdl = model or default_model(prov)
    tools = RECOLLECT_TOOLS + [FINISH_TOOL]

    ctx_bits = []
    if client.default_known_at is not None:
        ctx_bits.append(f"known_at={client.default_known_at}")
    if client.default_valid_at is not None:
        ctx_bits.append(f"valid_at={client.default_valid_at}")
    ctx_note = f" Pinned context: {', '.join(ctx_bits)}." if ctx_bits else ""
    user_prompt = f"{question}{ctx_note} Hard budget: at most {budget} Recollect tool calls before calling recollect_finish."

    if prov == "gemini":
        messages: list[dict[str, Any]] = [
            {"role": "system", "content": SYSTEM_PROMPT},
            {"role": "user", "parts": [{"text": user_prompt}]},
        ]
    else:
        messages = [
            {"role": "system", "content": SYSTEM_PROMPT},
            {"role": "user", "content": user_prompt},
        ]

    trace: list[dict[str, Any]] = []
    recollect_calls = 0
    max_turns = max(4, budget + 4)

    for _turn in range(max_turns):
        text, calls, raw_msg = _llm_step(prov, api_key, url, mdl, messages, tools)
        messages.append(raw_msg)
        if not calls:
            return {
                "status": "INCOMPLETE",
                "summary": text or "Model stopped without calling recollect_finish",
                "witness": [],
                "retracted_leads": sorted(client.observed_retracted),
                "remaining_frontier": client.remaining_frontier(),
                "snapshot_hash": client.snapshot_hash,
                "recollect_calls": recollect_calls,
                "budget": budget,
                "trace": trace,
            }

        tool_results: list[tuple[dict[str, Any], dict[str, Any]]] = []
        for tc in calls:
            name = tc["name"]
            args = tc["arguments"]
            if name == "recollect_finish":
                status = args.get("status", "INCOMPLETE")
                witness = args.get("witness") or []
                errs = client.verify_witness(witness)
                if errs and status == "COMPLETE":
                    result = {"verified": False, "errors": errs}
                    trace.append({"op": "VERIFY_REJECT", "args": args, "errors": errs})
                    if verbose:
                        print(f"  [VERIFY_REJECT] {'; '.join(errs)}", file=sys.stderr)
                    tool_results.append((tc, result))
                    continue
                retracted = sorted(set(args.get("retracted_leads") or []) | client.observed_retracted)
                verdict = {
                    "status": status,
                    "summary": args.get("summary", ""),
                    "witness": witness,
                    "retracted_leads": retracted,
                    "remaining_frontier": args.get("remaining_frontier") or ([] if status != "INCOMPLETE" else client.remaining_frontier()),
                    "snapshot_hash": client.snapshot_hash,
                    "recollect_calls": recollect_calls,
                    "budget": budget,
                    "trace": trace,
                }
                return verdict

            if recollect_calls >= budget:
                return {
                    "status": "INCOMPLETE",
                    "summary": f"Hard Recollect tool budget ({budget}) exhausted before verification closed",
                    "witness": [],
                    "retracted_leads": sorted(client.observed_retracted),
                    "remaining_frontier": client.remaining_frontier(),
                    "snapshot_hash": client.snapshot_hash,
                    "recollect_calls": recollect_calls,
                    "budget": budget,
                    "trace": trace,
                }

            recollect_calls += 1
            ok, data = client.call_tool(name, args)
            trace.append({"step": recollect_calls, "op": name, "args": args, "ok": ok})
            if verbose:
                print(f"  [{recollect_calls:02d}] {name} {json.dumps(args)}", file=sys.stderr)
            tool_results.append((tc, data))

        if prov == "openai":
            for tc, res in tool_results:
                messages.append({"role": "tool", "tool_call_id": tc["id"], "content": json.dumps(res)})
        elif prov == "anthropic":
            messages.append(
                {
                    "role": "user",
                    "content": [
                        {"type": "tool_result", "tool_use_id": tc["id"], "content": json.dumps(res)}
                        for tc, res in tool_results
                    ],
                }
            )
        else:
            messages.append(
                {
                    "role": "user",
                    "parts": [
                        {"functionResponse": {"name": tc["name"], "response": res}}
                        for tc, res in tool_results
                    ],
                }
            )

    return {
        "status": "INCOMPLETE",
        "summary": f"Max conversation turns ({max_turns}) reached before recollect_finish",
        "witness": [],
        "retracted_leads": sorted(client.observed_retracted),
        "remaining_frontier": client.remaining_frontier(),
        "snapshot_hash": client.snapshot_hash,
        "recollect_calls": recollect_calls,
        "budget": budget,
        "trace": trace,
    }


def serve_mcp(client: RecollectClient) -> None:
    """Stdio JSON-RPC 2.0 MCP server exposing the 5 Recollect iterated-walk tools."""

    def send(msg: dict[str, Any]) -> None:
        sys.stdout.write(json.dumps(msg) + "\n")
        sys.stdout.flush()

    for raw in sys.stdin:
        line = raw.strip()
        if not line:
            continue
        try:
            req = json.loads(line)
        except json.JSONDecodeError as e:
            send({"jsonrpc": "2.0", "id": None, "error": {"code": -32700, "message": str(e)}})
            continue
        req_id = req.get("id")
        method = req.get("method", "")
        params = req.get("params") or {}

        if method == "notifications/initialized":
            continue
        if method == "initialize":
            send(
                {
                    "jsonrpc": "2.0",
                    "id": req_id,
                    "result": {
                        "protocolVersion": "2024-11-05",
                        "capabilities": {"tools": {}},
                        "serverInfo": {"name": "recollect-walk", "version": "0.1.0"},
                    },
                }
            )
        elif method == "ping":
            send({"jsonrpc": "2.0", "id": req_id, "result": {}})
        elif method == "tools/list":
            send({"jsonrpc": "2.0", "id": req_id, "result": {"tools": RECOLLECT_TOOLS}})
        elif method == "tools/call":
            tname = params.get("name", "")
            targs = params.get("arguments") or {}
            ok, data = client.call_tool(tname, targs)
            send(
                {
                    "jsonrpc": "2.0",
                    "id": req_id,
                    "result": {
                        "isError": not ok,
                        "content": [{"type": "text", "text": json.dumps(data)}],
                    },
                }
            )
        elif req_id is not None:
            send(
                {
                    "jsonrpc": "2.0",
                    "id": req_id,
                    "error": {"code": -32601, "message": f"Method not found: {method}"},
                }
            )


def main() -> int:
    ap = argparse.ArgumentParser(description="LLM iterated-walk agent & stdio MCP server over Recollect HTTP")
    ap.add_argument("--mode", choices=["llm", "mcp"], default="llm")
    ap.add_argument("--url", default="http://127.0.0.1:7420", help="Recollect HTTP URL")
    ap.add_argument("--token", default=None, help="Optional Bearer token (or RECOLLECT_TOKEN env)")
    ap.add_argument("--known-at", type=int, default=None, help="Pin knowledge cutoff LSN")
    ap.add_argument("--valid-at", type=int, default=None, help="Pin valid-time timestamp (ms)")
    ap.add_argument("--budget", type=int, default=12, help="Hard Recollect tool-call budget (llm mode)")
    ap.add_argument("--provider", choices=["openai", "anthropic", "gemini"], default=None)
    ap.add_argument("--model", default=None)
    ap.add_argument("--base-url", default=None, help="Override LLM API base URL (e.g. Ollama http://127.0.0.1:11434/v1)")
    ap.add_argument("--embed-provider", choices=["gemini", "openai", "local-hash"], default=None)
    ap.add_argument("--embed-model", default=None, help="Default embedding model_id for recollect_similar (e.g. gemini-embedding-001@768)")
    ap.add_argument("--embed-dims", type=int, default=None)
    ap.add_argument("--embed-base-url", default=None)
    ap.add_argument("--question", default="Why is checkout experiencing latency spikes, which hypothesis was retracted, and what approved decision governs the compromised package?")
    ap.add_argument("--quiet", action="store_true")
    args = ap.parse_args()

    client = RecollectClient(
        url=args.url,
        token=args.token or env_token(),
        default_known_at=args.known_at,
        default_valid_at=args.valid_at,
        embed_provider=args.embed_provider,
        embed_model=args.embed_model,
        embed_dims=args.embed_dims,
        embed_base_url=args.embed_base_url,
    )
    if args.mode == "mcp":
        serve_mcp(client)
        return 0

    verdict = run_llm_walk(
        client=client,
        question=args.question,
        budget=args.budget,
        provider=args.provider,
        model=args.model,
        base_url=args.base_url,
        verbose=not args.quiet,
    )
    print(json.dumps(verdict, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
