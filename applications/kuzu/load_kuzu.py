#!/usr/bin/env python3
"""Load a Recollect Kuzu export bundle into embedded KuzuDB and run sample Cypher queries."""

import argparse
import pathlib
import shutil
import sys

import kuzu


def main() -> int:
    ap = argparse.ArgumentParser(description="Load a Recollect Kuzu export bundle into KuzuDB.")
    ap.add_argument("--bundle", required=True, help="Directory produced by recollect_kuzu --out-dir")
    ap.add_argument("--db", required=True, help="Target KuzuDB directory (recreated if --fresh)")
    ap.add_argument("--fresh", action="store_true", help="Remove existing --db before loading")
    args = ap.parse_args()

    bundle = pathlib.Path(args.bundle).resolve()
    cypher_file = bundle / "load.cypher"
    if not cypher_file.exists():
        print(f"error: missing {cypher_file}", file=sys.stderr)
        return 2

    db_path = pathlib.Path(args.db).resolve()
    if args.fresh and db_path.exists():
        if db_path.is_dir():
            shutil.rmtree(db_path)
        else:
            db_path.unlink()

    db = kuzu.Database(str(db_path))
    conn = kuzu.Connection(db)

    statements = [
        s.strip()
        for s in cypher_file.read_text().splitlines()
        if s.strip() and not s.strip().startswith("//")
    ]
    for stmt in statements:
        conn.execute(stmt)

    meta = conn.execute(
        "MATCH (m:recollect_snapshot_meta) "
        "RETURN m.lineage, m.known_at, m.valid_at, m.node_count, m.edge_count, "
        "m.observation_count, m.canonical_hash"
    ).get_all()
    print("Snapshot metadata:", meta)

    obs = conn.execute(
        "MATCH (o:recollect_ref_observations) "
        "RETURN o.source_type, o.source_key, o.edge_kind, o.target_key, o.status, o.detail"
    ).get_all()
    print(f"Ref observations ({len(obs)}):")
    for row in obs:
        print(" ", row)

    try:
        exposed = conn.execute(
            "MATCH (s:service)-[:depends_on*1..4]->(p:package)<-[:affects]-(a:advisory) "
            "RETURN DISTINCT s.key, p.key, a.key ORDER BY s.key, p.key, a.key"
        ).get_all()
        print(f"Exposed services via multi-hop Cypher ({len(exposed)}):")
        for row in exposed:
            print(" ", row)
    except RuntimeError:
        pass

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
