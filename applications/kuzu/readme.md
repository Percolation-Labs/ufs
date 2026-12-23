# KuzuDB Temporal Graph Projector & Incident Forensics Example

KuzuDB is an optional downstream graph-database application of Recollect (`ufs`).
Core `ufs` stays pure OCaml with zero C++ or Python graph-DB dependencies; this
projector turns any bitemporal snapshot at `(known_at, valid_at)` into typed
KuzuDB CSV tables and an executable `load.cypher` script.

```text
Recollect committed log -> GET /v1/reconstruct?known_at=K&valid_at=V
                        -> recollect_kuzu -> nodes_*.csv (with typed p_* columns)
                                          -> rel_*.csv (multi-pair + provenance status)
                                          -> observations.csv + snapshot_meta.csv + load.cypher
                        -> KuzuDB (multi-hop SHORTEST paths, RPC cascades, GROUP BY, provenance)
```

## Schema projection

- **Typed node tables (`nodes_<entity_type>.csv`):** Base Recollect columns (`key`, `rev`, `lsn`, `valid_from_ms`, `valid_to_ms`, `schema`, `author`, `payload`) plus automatically promoted `p_<field>` columns inferred from top-level scalar JSON payload fields (`INT64`, `BOOL`, or `STRING`)—so Cypher filters like `WHERE s.p_env = 'prod' AND a.p_cvss >= 70` work natively.
- **Multi-pair relationship tables (`rel_<edge_kind>__<src>__to__<dst>.csv`):** Multi-pair edge kinds (e.g. `depends_on` across `service -> package` and `package -> package`) share one Kuzu `REL TABLE` so variable-length Cypher hops (`-[:depends_on* SHORTEST 1..5]->`) traverse seamlessly.
- **Provenance & snapshot tables:** `recollect_ref_observations` holds all `changed`, `retracted`, `unavailable`, and `outside_coverage` findings (so retracted targets never break `COPY`), and `recollect_snapshot_meta` pins the graph to Recollect's `lineage`, `known_at`, `valid_at`, and `canonical_hash`.

## Cloud Production & Incident Forensics Demo

`recollect_kuzu_seed` populates a 6-entity-type (`team`, `package`, `service`, `advisory`, `incident`, `claim`), 7-edge-kind (`owned_by`, `depends_on`, `calls`, `affects`, `impacts`, `attributed_to`, `cites`) bitemporal dataset across three landmarks:

- **`T1` (Friday release, `valid=1500`):** 12 services, 10 packages (4 hops deep), 5 teams, and `signoff-soc2-q4` clean (`0` CVEs).
- **`T2` (Monday crisis, `valid=1500` & `valid=2500`):** Retroactive critical zero-day `cve-2026-4109` (CVSS 98, backdated to Friday), bounded `cve-2026-4115` (`valid_to=2200`), false-positive `cve-2026-4199`, active SEV1/SEV2 incidents, and emergency package upgrades invalidating pinned dependencies and `signoff-soc2-q4`.
- **`T3` (Tuesday forensics, `valid=1500`):** False-positive `cve-2026-4199` retracted, clearing false exposure and flagging `inc-2043` and `triage-2043` as `retracted`.

```sh
# 1. Start Recollect and seed the forensics timeline
dune exec bin/recollectd.exe -- --dir /tmp/recollect-forensics --port 7420
eval "$(dune exec applications/kuzu/recollect_kuzu_seed.exe -- --url http://127.0.0.1:7420)"

# 2. Export Monday's retroactive audit of Friday's release (T2 @ valid=1500)
dune exec applications/kuzu/recollect_kuzu.exe -- \
  --url http://127.0.0.1:7420 --known-at "$T2_CRISIS_LSN" --valid-at 1500 \
  --out-dir /tmp/kuzu-t2

# 3. Load into embedded KuzuDB and run the 6-query forensics suite
mkdir -p /tmp/kuzu-db
uv run --with kuzu python3 applications/kuzu/load_kuzu.py \
  --bundle /tmp/kuzu-t2 --db /tmp/kuzu-db/forensics.kuzu --fresh --forensics

# 4. Browse interactively in the official Kuzu Explorer UI
docker run -d --name kuzu-recollect-explorer -p 8011:8000 \
  -v /tmp/kuzu-db:/database -e KUZU_FILE=forensics.kuzu -e MODE=READ_ONLY \
  kuzudb/explorer:latest
# Open http://127.0.0.1:8011 and run: MATCH (a)-[r]->(b) RETURN * LIMIT 120;
# Stop when done: docker rm -f kuzu-recollect-explorer
```

## Or walk this exact graph directly without projecting to Kuzu

If an agent needs to investigate this same forensics dataset interactively
without exporting CSVs or running KuzuDB, Recollect's HTTP walking and vector
predicate endpoints (`/v1/catalog`, `POST /v1/index/search`,
`GET /v1/graph?direction=both`, `/v1/entity`, `/v1/history`) let it enter via
semantic likeness (Google Gemini, OpenAI/Ollama, or offline `local-hash`) and
traverse the live bitemporal log directly:

```sh
# Populate the off-Raft quantized vector sidecar via /v1/replay
python3 applications/iter_walk/embed_worker.py \
  --url http://127.0.0.1:7420 \
  --fields title,summary,note,verdict,severity,env,oncall,domain,role \
  --provider local-hash --dims 256 --once

# Connect an LLM or MCP client directly to Recollect (no Kuzu projection)
python3 applications/iter_walk/agent_walk.py --mode mcp --url http://127.0.0.1:7420
```

See [applications/iter_walk/readme.md](../iter_walk/readme.md) for the full
4-turn worked exploration trace (including `T1`/`T2`/`T3` bitemporal vector
rewind, pin drift, and retraction pruning) and Google Gemini embedding options.

### Example analytical Cypher queries

```cypher
// 1. Shortest multi-hop attack chain from prod services to high/critical CVEs
MATCH path = (s:service)-[:depends_on* SHORTEST 1..5]->(p:package)
MATCH (a:advisory)-[:affects]->(p)
WHERE s.p_env = 'prod' AND a.p_cvss >= 70
RETURN s.key, a.key, a.p_cvss, length(path) AS hops,
       list_transform(nodes(path), n -> n.key) AS chain
ORDER BY a.p_cvss DESC, hops ASC;

// 2. Runtime RPC cascade: prod services that don't depend on the package directly,
//    but CALL a critically compromised service (up to 3 RPC hops away)
MATCH (caller:service)-[:calls*1..3]->(direct:service)-[:depends_on*1..5]->(p:package)<-[:affects]-(a:advisory)
WHERE caller.p_env = 'prod' AND a.p_severity = 'critical'
  AND NOT EXISTS { MATCH (caller)-[:depends_on*1..5]->(p) }
RETURN DISTINCT caller.key, caller.p_rps, direct.key, a.key
ORDER BY caller.p_rps DESC;

// 3. Team on-call blast-radius aggregation (services, CVEs, max CVSS, exposed RPS)
MATCH (t:team)<-[:owned_by]-(s:service)-[:depends_on*1..5]->(p:package)
MATCH (a:advisory)-[:affects]->(p)
WHERE s.p_env = 'prod'
RETURN t.key, t.p_oncall, COUNT(DISTINCT s.key) AS exposed_svcs,
       COUNT(DISTINCT a.key) AS active_cves, MAX(DISTINCT a.p_cvss) AS max_cvss
ORDER BY max_cvss DESC, exposed_svcs DESC;

// 4. Compliance & provenance audit: invalidated sign-offs, stale pins, retracted citations
MATCH (o:recollect_ref_observations)
RETURN o.source_type, o.source_key, o.edge_kind, o.target_key, o.status, o.detail
ORDER BY o.status, o.source_key;
```
