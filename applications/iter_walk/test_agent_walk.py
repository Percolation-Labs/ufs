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
        print("PASS: agent_walk.py LLM tool loop (with witness verification & hard budget) + stdio MCP server verified live")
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
