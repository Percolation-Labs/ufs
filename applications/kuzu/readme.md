# KuzuDB Temporal Graph Projector

KuzuDB is an optional downstream graph-database application of Recollect (`ufs`).
Core `ufs` stays pure OCaml with zero C++ or Python graph-DB dependencies; this
projector turns any bitemporal snapshot at `(known_at, valid_at)` into reviewable,
bulk-loadable KuzuDB CSV tables and an executable `load.cypher` script.

```text
Recollect committed log -> GET /v1/reconstruct?known_at=K&valid_at=V
                        -> recollect_kuzu -> nodes_*.csv + rel_*.csv + observations.csv + load.cypher
                        -> KuzuDB (multi-hop Cypher queries over any point in history)
```

## What it exports

For each snapshot, `--out-dir` contains:

- `nodes_<entity_type>.csv` — one CSV per surviving `entity_type` (`PRIMARY KEY (key)`), preserving `rev`, `lsn`, `valid_from_ms`, `valid_to_ms`, `schema`, `author`, and `payload`.
- `rel_<edge_kind>__<src_type>__to__<dst_type>.csv` — one CSV per resolved relationship pair, annotated with `src_rev`, `target_rev`, `status` (`ok` or `changed`), and `detail`. Multi-pair edge kinds (such as `depends_on` for both `service -> package` and `package -> package`) are declared in one Kuzu `REL TABLE` so variable-length Cypher hops (`-[:depends_on*1..4]->`) traverse across node types seamlessly.
- `observations.csv` — loaded into `recollect_ref_observations` so `changed`, `retracted`, `unavailable`, and `outside_coverage` provenance findings remain queryable even when a target node was retracted.
- `snapshot_meta.csv` & `manifest.json` — pins `lineage`, `stream`, `known_at`, `valid_at`, `projector_version`, and `canonical_hash`.
- `load.cypher` — complete `CREATE NODE TABLE` / `CREATE REL TABLE` / `COPY ... FROM` script.

## Quickstart: export from live Recollect and query in KuzuDB

```sh
# 1. Start Recollect and seed a supply-chain graph (or use your own stream)
dune exec bin/recollectd.exe -- --dir /tmp/recollect-kuzu --port 7420
dune exec applications/graph_bench/recollect_graph_bench.exe -- \
  --url http://127.0.0.1:7420 --events 500 --batch-size 50 --workers 2

# 2. Export a historical bitemporal slice into a Kuzu bundle
dune exec applications/kuzu/recollect_kuzu.exe -- \
  --url http://127.0.0.1:7420 \
  --valid-at 1500 \
  --out-dir /tmp/kuzu-export

# 3. Load into embedded KuzuDB and run multi-hop Cypher queries (requires Python kuzu or uv)
uv run --with kuzu python3 applications/kuzu/load_kuzu.py \
  --bundle /tmp/kuzu-export --db /tmp/recollect.kuzu --fresh
```

Example Cypher queries once loaded:

```cypher
// Multi-hop transitive vulnerability blast radius at (known_at, valid_at)
MATCH (s:service)-[:depends_on*1..4]->(p:package)<-[:affects]-(a:advisory)
RETURN DISTINCT s.key, p.key, a.key ORDER BY s.key;

// Surface every stale pinned dependency (Changed) or retracted citation (Retracted)
MATCH (o:recollect_ref_observations)
RETURN o.source_type, o.source_key, o.edge_kind, o.target_key, o.status, o.detail;
```
