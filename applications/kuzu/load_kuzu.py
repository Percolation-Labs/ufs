#!/usr/bin/env python3
"""Load a Recollect Kuzu export bundle into embedded KuzuDB and run analytical Cypher queries."""

import argparse
import pathlib
import shutil
import sys

import kuzu


def run_opt(conn: kuzu.Connection, title: str, cypher: str) -> list:
    try:
        rows = conn.execute(cypher).get_all()
        print(f"\n[{title}] ({len(rows)} rows)")
        for row in rows:
            print(" ", row)
        return rows
    except RuntimeError as exc:
        print(f"\n[{title}] (skipped: {exc})")
        return []


def load_bundle(bundle: pathlib.Path, db_path: pathlib.Path, fresh: bool) -> kuzu.Connection:
    cypher_file = bundle / "load.cypher"
    if not cypher_file.exists():
        raise FileNotFoundError(f"missing {cypher_file}")
    if fresh and db_path.exists():
        if db_path.is_dir():
            shutil.rmtree(db_path)
        else:
            db_path.unlink()
    db = kuzu.Database(str(db_path))
    conn = kuzu.Connection(db)
    for line in cypher_file.read_text().splitlines():
        stmt = line.strip()
        if stmt and not stmt.startswith("//"):
            conn.execute(stmt)
    return conn


def main() -> int:
    ap = argparse.ArgumentParser(description="Load a Recollect Kuzu export bundle into KuzuDB.")
    ap.add_argument("--bundle", required=True, help="Directory produced by recollect_kuzu --out-dir")
    ap.add_argument("--db", required=True, help="Target KuzuDB path")
    ap.add_argument("--fresh", action="store_true", help="Remove existing --db before loading")
    ap.add_argument("--forensics", action="store_true", help="Run the full 6-query forensics suite")
    args = ap.parse_args()

    conn = load_bundle(pathlib.Path(args.bundle).resolve(), pathlib.Path(args.db).resolve(), args.fresh)

    run_opt(
        conn,
        "Snapshot Metadata",
        "MATCH (m:recollect_snapshot_meta) "
        "RETURN m.lineage, m.known_at, m.valid_at, m.node_count, m.edge_count, "
        "m.observation_count, m.canonical_hash",
    )

    run_opt(
        conn,
        "Q1: Multi-Hop Shortest CVE Attack Paths (prod, CVSS >= 70)",
        "MATCH path = (s:service)-[:depends_on* SHORTEST 1..5]->(p:package) "
        "MATCH (a:advisory)-[:affects]->(p) "
        "WHERE s.p_env = 'prod' AND a.p_cvss >= 70 "
        "RETURN s.key AS service, s.p_tier AS tier, a.key AS cve, a.p_severity AS sev, "
        "a.p_cvss AS cvss, length(path) AS hops, list_transform(nodes(path), n -> n.key) AS attack_chain "
        "ORDER BY cvss DESC, hops ASC, service ASC",
    )

    if args.forensics:
        run_opt(
            conn,
            "Q2: Runtime RPC Cascade (indirect callers of critically exposed prod services)",
            "MATCH (caller:service)-[:calls*1..3]->(direct:service)-[:depends_on*1..5]->(p:package)<-[:affects]-(a:advisory) "
            "WHERE caller.p_env = 'prod' AND a.p_severity = 'critical' "
            "AND NOT EXISTS { MATCH (caller)-[:depends_on*1..5]->(p) } "
            "RETURN DISTINCT caller.key AS indirect_caller, caller.p_rps AS rps, "
            "direct.key AS compromised_callee, a.key AS cve "
            "ORDER BY rps DESC, indirect_caller ASC",
        )

        run_opt(
            conn,
            "Q3: Team On-Call Exposure & Blast-Radius Aggregation (GROUP BY team)",
            "MATCH (t:team)<-[:owned_by]-(s:service)-[:depends_on*1..5]->(p:package) "
            "MATCH (a:advisory)-[:affects]->(p) "
            "WHERE s.p_env = 'prod' "
            "RETURN t.key AS team, t.p_oncall AS oncall, "
            "COUNT(DISTINCT s.key) AS exposed_svcs, COUNT(DISTINCT a.key) AS active_cves, "
            "MAX(DISTINCT a.p_cvss) AS max_cvss, SUM(DISTINCT s.p_rps) AS exposed_rps "
            "ORDER BY max_cvss DESC, exposed_svcs DESC, team ASC",
        )

        run_opt(
            conn,
            "Q4: Production Package Hub Centrality (transitive prod dependents)",
            "MATCH (s:service)-[:depends_on*1..5]->(p:package) "
            "WHERE s.p_env = 'prod' "
            "RETURN p.key AS pkg, p.p_version AS version, COUNT(DISTINCT s.key) AS prod_dependents "
            "ORDER BY prod_dependents DESC, pkg ASC LIMIT 6",
        )

        run_opt(
            conn,
            "Q5: Active Incident -> Root-Cause CVE -> Impacted Team Correlation",
            "MATCH (inc:incident)-[:impacts]->(s:service)-[:owned_by]->(t:team), "
            "(inc)-[:attributed_to]->(a:advisory) "
            "RETURN inc.key AS incident, inc.p_sev AS sev, s.key AS service, "
            "t.key AS team, a.key AS cve, a.p_cvss AS cvss "
            "ORDER BY cvss DESC, incident ASC, service ASC",
        )

    run_opt(
        conn,
        "Q6: Provenance Audit (Changed stale pins & Retracted citations)",
        "MATCH (o:recollect_ref_observations) "
        "RETURN o.source_type, o.source_key, o.edge_kind, o.target_type, "
        "o.target_key, o.status, o.detail "
        "ORDER BY o.status ASC, o.source_type ASC, o.source_key ASC",
    )

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
