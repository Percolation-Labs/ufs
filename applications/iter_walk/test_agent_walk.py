#!/usr/bin/env python3
"""End-to-end tests for agent_walk.py against a live recollectd server:
  1. Full LLM tool-calling loop over local OpenAI-compatible mock server:
     - orient (/v1/catalog) -> index retrieve (/v1/index?q=...) -> bidirectional
       expand (/v1/graph) -> retracted-lead pruning -> witness hallucination
       rejection -> hydrate (/v1/entity + /v1/history) -> verified COMPLETE.
  2. Hard budget guard: forces INCOMPLETE with remaining frontier when exhausted.
  3. Full stdio JSON-RPC 2.0 MCP server handshake + all 5 tools/call live.
"""

from __future__ import annotations

import http.server
import json
import os
import shutil
import socket
import subprocess
import sys
import tempfile
import threading
import time
import urllib.request
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import agent_walk  # noqa: E402
import embed_worker  # noqa: E402


def free_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def wait_health(url: str) -> None:
    deadline = time.time() + 10.0
    while time.time() < deadline:
        try:
            with urllib.request.urlopen(f"{url}/health", timeout=2) as r:
                if r.status == 200:
                    return
        except Exception:
            time.sleep(0.05)
    raise RuntimeError(f"recollectd failed to start at {url}")


class ScriptedOpenAI(http.server.BaseHTTPRequestHandler):
    """Deterministic OpenAI /v1/chat/completions mock driving real tool calls."""

    script: list[dict] = []
    idx: int = 0

    def log_message(self, fmt: str, *args) -> None:  # noqa: A002
        return

    def do_POST(self) -> None:
        length = int(self.headers.get("Content-Length", "0"))
        _ = self.rfile.read(length)
        step = self.__class__.script[self.__class__.idx]
        self.__class__.idx += 1
        resp = {"id": f"chatcmpl-{self.__class__.idx}", "choices": [{"message": step}]}
        body = json.dumps(resp).encode("utf-8")
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


def make_tool_msg(call_id: str, name: str, args: dict) -> dict:
    return {
        "role": "assistant",
        "content": None,
        "tool_calls": [
            {"id": call_id, "type": "function", "function": {"name": name, "arguments": json.dumps(args)}}
        ],
    }


def start_mock_llm(script: list[dict]) -> tuple[http.server.HTTPServer, str]:
    class Handler(ScriptedOpenAI):
        pass

    Handler.script = script
    Handler.idx = 0
    srv = http.server.HTTPServer(("127.0.0.1", 0), Handler)
    port = srv.server_address[1]
    th = threading.Thread(target=srv.serve_forever, daemon=True)
    th.start()
    return srv, f"http://127.0.0.1:{port}/v1"


def seed_scenario(recollect_url: str, walk_exe: str) -> tuple[int, int, int]:
    out = subprocess.check_output([walk_exe, "--url", recollect_url, "--demo"], text=True)
    for line in out.splitlines():
        if line.startswith("Seeded change-control scenario:"):
            parts = dict(tok.split("=") for tok in line.split(":")[1].strip().split())
            return int(parts["T1"]), int(parts["T2"]), int(parts["T3"])
    raise RuntimeError(f"Could not parse landmarks from:\n{out}")


def test_llm_verified_walk(url: str, t3: int) -> None:
    script = [
        make_tool_msg("c1", "recollect_catalog", {}),
        make_tool_msg("c2", "recollect_index", {"q": "checkout latency"}),
        make_tool_msg("c3", "recollect_expand", {"entity_type": "incident", "key": "inc-404", "direction": "both", "depth": 1}),
        make_tool_msg("c4", "recollect_expand", {"entity_type": "evidence", "key": "ev-pcap-88", "direction": "both", "depth": 1}),
        make_tool_msg("c5", "recollect_expand", {"entity_type": "package", "key": "tls-core", "direction": "in", "depth": 1}),
        make_tool_msg("c6", "recollect_expand", {"entity_type": "advisory", "key": "cve-2026-4109", "direction": "in", "depth": 1}),
        # Deliberate hallucination attempt: wrong rev=99 -> must be REJECTED by witness verifier!
        make_tool_msg(
            "c7",
            "recollect_finish",
            {
                "status": "COMPLETE",
                "summary": "Hallucinated rev test",
                "witness": [{"entity_type": "decision", "key": "adr-021", "rev": 99, "lsn": 999, "role": "governing_decision"}],
            },
        ),
        # Correct recovery: hydrate decision + check history, then submit verified witnesses
        make_tool_msg("c8", "recollect_entity", {"entity_type": "decision", "key": "adr-021"}),
        make_tool_msg("c9", "recollect_history", {"entity_type": "decision", "key": "adr-021"}),
        make_tool_msg(
            "c10",
            "recollect_finish",
            {
                "status": "COMPLETE",
                "summary": "tls-core hit by cve-2026-4109; governed by approved adr-021; cache hypothesis retracted",
                "witness": [
                    {"entity_type": "incident", "key": "inc-404", "rev": 1, "lsn": 12, "role": "trigger_incident"},
                    {"entity_type": "advisory", "key": "cve-2026-4109", "rev": 1, "lsn": 13, "role": "critical_advisory"},
                    {"entity_type": "decision", "key": "adr-021", "rev": 1, "lsn": 16, "role": "governing_decision"},
                ],
                "retracted_leads": ["claim:clm-cache-regression"],
            },
        ),
    ]
    srv, llm_url = start_mock_llm(script)
    try:
        client = agent_walk.RecollectClient(url=url, default_known_at=t3, default_valid_at=2500)
        res = agent_walk.run_llm_walk(
            client=client,
            question="Investigate checkout latency",
            budget=10,
            provider="openai",
            model="mock-gpt",
            base_url=llm_url,
            verbose=False,
        )
        assert res["status"] == "COMPLETE", f"expected COMPLETE, got {res}"
        assert any(t.get("op") == "VERIFY_REJECT" for t in res["trace"]), "hallucinated witness must trigger VERIFY_REJECT"
        assert "claim:clm-cache-regression" in res["retracted_leads"], "must capture retracted lead"
        assert len(res["witness"]) == 3
        assert res["snapshot_hash"], "must pin snapshot_hash"
    finally:
        srv.shutdown()


def test_llm_hard_budget(url: str, t3: int) -> None:
    script = [
        make_tool_msg("b1", "recollect_catalog", {}),
        make_tool_msg("b2", "recollect_index", {"q": "checkout latency"}),
        make_tool_msg("b3", "recollect_expand", {"entity_type": "incident", "key": "inc-404"}),
    ]
    srv, llm_url = start_mock_llm(script)
    try:
        client = agent_walk.RecollectClient(url=url, default_known_at=t3, default_valid_at=2500)
        res = agent_walk.run_llm_walk(
            client=client,
            question="Investigate checkout latency",
            budget=2,
            provider="openai",
            model="mock-gpt",
            base_url=llm_url,
            verbose=False,
        )
        assert res["status"] == "INCOMPLETE", f"expected INCOMPLETE on budget=2, got {res}"
        assert res["recollect_calls"] == 2
        assert "incident:inc-404" in res["remaining_frontier"]
    finally:
        srv.shutdown()


def test_mcp_stdio(url: str, t3: int) -> None:
    proc = subprocess.Popen(
        [sys.executable, str(HERE / "agent_walk.py"), "--mode", "mcp", "--url", url, "--known-at", str(t3), "--valid-at", "2500"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    assert proc.stdin is not None and proc.stdout is not None

    def rpc(msg: dict) -> dict | None:
        proc.stdin.write(json.dumps(msg) + "\n")
        proc.stdin.flush()
        if "id" not in msg:
            return None
        line = proc.stdout.readline()
        return json.loads(line)

    try:
        init = rpc({"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {}})
        assert init and init["result"]["serverInfo"]["name"] == "recollect-walk"
        rpc({"jsonrpc": "2.0", "method": "notifications/initialized"})

        listed = rpc({"jsonrpc": "2.0", "id": 2, "method": "tools/list", "params": {}})
        tool_names = [t["name"] for t in listed["result"]["tools"]]
        assert tool_names == [
            "recollect_catalog",
            "recollect_index",
            "recollect_similar",
            "recollect_expand",
            "recollect_entity",
            "recollect_history",
        ]

        cat = rpc({"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "recollect_catalog", "arguments": {}}})
        cat_data = json.loads(cat["result"]["content"][0]["text"])
        assert not cat["result"]["isError"] and cat_data["node_count"] == 14

        idx = rpc({"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "recollect_index", "arguments": {"q": "checkout latency"}}})
        idx_data = json.loads(idx["result"]["content"][0]["text"])
        assert idx_data["count"] == 1 and idx_data["matches"][0]["key"] == "inc-404"

        exp = rpc(
            {
                "jsonrpc": "2.0",
                "id": 5,
                "method": "tools/call",
                "params": {"name": "recollect_expand", "arguments": {"entity_type": "incident", "key": "inc-404", "direction": "both", "depth": 1}},
            }
        )
        exp_data = json.loads(exp["result"]["content"][0]["text"])
        assert exp_data["found"] is True and exp_data["edge_count"] == 3
        assert any(o["status"] == "retracted" for o in exp_data["ref_observations"])

        ent = rpc(
            {
                "jsonrpc": "2.0",
                "id": 6,
                "method": "tools/call",
                "params": {"name": "recollect_entity", "arguments": {"entity_type": "decision", "key": "adr-021"}},
            }
        )
        ent_data = json.loads(ent["result"]["content"][0]["text"])
        assert ent_data["found"] is True and ent_data["row"]["key"] == "adr-021"

        hist = rpc(
            {
                "jsonrpc": "2.0",
                "id": 7,
                "method": "tools/call",
                "params": {"name": "recollect_history", "arguments": {"entity_type": "decision", "key": "adr-014"}},
            }
        )
        hist_data = json.loads(hist["result"]["content"][0]["text"])
        assert len(hist_data["revisions"]) == 2
    finally:
        proc.stdin.close()
        proc.wait(timeout=5)


def test_subtle_vector_entry_walk(url: str, t3: int) -> None:
    """Zero-keyword-overlap query enters the log via vector predicate, then walks the graph."""
    # Use small batch_limit=5 to verify multi-batch pagination catches up across all frames
    sync = embed_worker.sync_once(
        url=url, fields=["summary"], provider="local-hash", model_id="local-hash@256", dims=256, batch_limit=5
    )
    assert sync["indexed"] >= 10 and sync["indexed_up_to_lsn"] == t3, f"expected full multi-batch catchup to {t3}, got {sync}"

    client = agent_walk.RecollectClient(url=url, default_known_at=t3, default_valid_at=2500)
    # 1. Pure keyword probe with divergent phrasing finds ZERO matches
    ok_kw, kw_data = client.call_tool("recollect_index", {"q": "payments stall certificate"})
    assert ok_kw and kw_data["count"] == 0, f"expected 0 keyword hits for divergent phrasing, got {kw_data}"

    # 2. Vector entry probe (POST /v1/index/search) lands on inc-404 / tls-core with zero word overlap!
    ok_sim, sim_data = client.call_tool(
        "recollect_similar",
        {"text": "payments stall during certificate rotation", "model_id": "local-hash@256", "k": 5},
    )
    assert ok_sim and sim_data["mode"] == "vector" and sim_data["unindexed_tail_count"] == 0
    top_keys = [m["key"] for m in sim_data["matches"]]
    assert "inc-404" in top_keys[:3], f"expected inc-404 in top-3 semantic entry points, got {top_keys}"
    assert "clm-cache-regression" not in top_keys, "retracted claim must not leak into vector entry hits"

    # 3. Immediately hand the semantic anchor into deterministic /v1/graph expansion
    ok_exp, exp_data = client.call_tool(
        "recollect_expand",
        {"entity_type": "incident", "key": "inc-404", "direction": "both", "depth": 1},
    )
    assert ok_exp and exp_data["found"] is True and any(o["status"] == "retracted" for o in exp_data["ref_observations"])


def test_gemini_embeddings_wire_format(url: str, t3: int) -> None:
    """Verify Google Gemini batchEmbedContents REST contract + Matryoshka truncation end-to-end."""
    captured: list[dict] = []

    class GeminiEmbedHandler(http.server.BaseHTTPRequestHandler):
        def log_message(self, fmt: str, *args) -> None:  # noqa: A002
            return

        def do_POST(self) -> None:
            assert self.path == "/v1beta/models/gemini-embedding-001:batchEmbedContents", f"bad path {self.path}"
            assert self.headers.get("x-goog-api-key") == "test-gemini-key"
            body = json.loads(self.rfile.read(int(self.headers.get("Content-Length", "0"))))
            captured.append(body)
            embs = []
            for req in body["requests"]:
                assert req["model"] == "models/gemini-embedding-001"
                dims = req["outputDimensionality"]
                text = req["content"]["parts"][0]["text"]
                # Return unnormalized vector to verify client-side L2 normalization
                raw = [x * 3.5 for x in embed_worker.embed_local_hash(text, dims=dims)]
                embs.append({"values": raw})
            resp = json.dumps({"embeddings": embs}).encode("utf-8")
            self.send_response(200)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(resp)))
            self.end_headers()
            self.wfile.write(resp)

    srv = http.server.HTTPServer(("127.0.0.1", 0), GeminiEmbedHandler)
    th = threading.Thread(target=srv.serve_forever, daemon=True)
    th.start()
    gem_url = f"http://127.0.0.1:{srv.server_address[1]}/v1beta"
    prev_key = os.environ.get("GEMINI_API_KEY")
    os.environ["GEMINI_API_KEY"] = "test-gemini-key"
    try:
        sync = embed_worker.sync_once(
            url=url,
            fields=["summary"],
            provider="gemini",
            model_id="gemini-embedding-001@256",
            dims=256,
            base_url=gem_url,
        )
        assert sync["model_id"] == "gemini-embedding-001@256" and sync["indexed"] >= 10
        assert captured[0]["requests"][0]["taskType"] == "RETRIEVAL_DOCUMENT"

        client = agent_walk.RecollectClient(
            url=url,
            default_known_at=t3,
            default_valid_at=2500,
            embed_provider="gemini",
            embed_model="gemini-embedding-001@256",
            embed_dims=256,
            embed_base_url=gem_url,
        )
        ok_sim, sim_data = client.call_tool(
            "recollect_similar",
            {"text": "payments stall during certificate rotation", "k": 5},
        )
        assert ok_sim and sim_data["model_id"] == "gemini-embedding-001@256"
        assert captured[1]["requests"][0]["taskType"] == "RETRIEVAL_QUERY"
        assert "inc-404" in [m["key"] for m in sim_data["matches"][:3]]
    finally:
        if prev_key is None:
            os.environ.pop("GEMINI_API_KEY", None)
        else:
            os.environ["GEMINI_API_KEY"] = prev_key
        srv.shutdown()


def main() -> int:
    recollectd = os.environ.get("RECOLLECTD_EXE", str(HERE.parent.parent / "_build/default/bin/recollectd.exe"))
    walk_exe = os.environ.get("RECOLLECT_WALK_EXE", str(HERE.parent.parent / "_build/default/applications/iter_walk/recollect_walk.exe"))
    tmpdir = tempfile.mkdtemp(prefix="ufs-agent-walk-")
    port = free_port()
    url = f"http://127.0.0.1:{port}"
    srv = subprocess.Popen(
        [recollectd, "--dir", tmpdir, "--port", str(port), "--stream", "main"],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    try:
        wait_health(url)
        _t1, _t2, t3 = seed_scenario(url, walk_exe)
        test_llm_verified_walk(url, t3)
        test_llm_hard_budget(url, t3)
        test_mcp_stdio(url, t3)
        test_subtle_vector_entry_walk(url, t3)
        test_gemini_embeddings_wire_format(url, t3)
        print("PASS: agent_walk.py LLM tool loop + stdio MCP server + Gemini & local-hash vector entry walks verified live")
        return 0
    finally:
        srv.terminate()
        try:
            srv.wait(timeout=5)
        except subprocess.TimeoutExpired:
            srv.kill()
        shutil.rmtree(tmpdir, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())
