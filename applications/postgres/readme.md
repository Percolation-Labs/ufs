# PostgreSQL application example

PostgreSQL is an optional downstream application of UFS. The storage core owns
durable records, committed replay and retry identity; the application owns SQL,
database connections, materialized views and destination recovery. Running UFS
must not require PostgreSQL or its client libraries.

```text
UFS committed history → versioned temporal snapshot → SQL export → PostgreSQL
                                                        application boundary
```

## Export a snapshot

From the repository root, with Recollect serving the example data on port 7420:

```sh
dune exec applications/postgres/recollect_project.exe -- \
  --url http://127.0.0.1:7420 \
  --known-at 3 --valid-at 907 \
  --out /tmp/recollect_projection.sql \
  --cursor /tmp/recollect_export_cursor.json \
  --verify
```

Choose `known_at` and `valid_at` for the source data being explored. Review the
generated DDL and transactional upserts before applying them to a disposable
database. SQL generation does not execute a database transaction.

Treat `--verify` as a check of the exported source snapshot, not proof of
PostgreSQL convergence. Treat the cursor file as an export cursor, not evidence
that PostgreSQL has applied the SQL. Repeated upserts handle rows present in the
snapshot; they do not constitute full snapshot replacement when rows disappear.

## Application contract

A continuously maintained projection must:

- Bind its cursor to source lineage, stream and interpretation version, and
  identify the temporal view being materialized.
- Apply changes and advance its database cursor in the same transaction;
  retries must preserve the resulting view.
- Reconcile deleted, retracted or otherwise absent rows within that view's
  scope, including an empty snapshot, without deleting unrelated data.
- Verify convergence by reading PostgreSQL rows back and comparing their
  canonical representation with the corresponding source snapshot.

Keep SQL-specific implementation and integration tests within this application
boundary. The core supplies reusable committed data and temporal interpretation;
it must not acquire PostgreSQL-specific behavior to support the example.

See [system contracts](../../docs/system-elements.md) for replay, retention and
projection boundaries.
