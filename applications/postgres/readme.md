# PostgreSQL application example

PostgreSQL is an optional downstream application of UFS. The storage core owns
durable records, committed replay and retry identity; the application owns SQL,
database connections, materialized views and destination recovery. Running UFS
must not require PostgreSQL or its client libraries.

```text
UF / UFD -> UFS (recollectd) -> optional continuous Postgres feed (/v1/replay) -> PostgreSQL
                                                                                   application boundary
```

Two pure-OCaml SQL projection modes are provided in `applications/postgres/`:

1. **Continuous delta feed (`Pg_feed`)**: consumes committed frames from
   `GET /v1/replay?after_lsn=N&limit=M` and emits one atomic
   `BEGIN; ... COMMIT;` PostgreSQL transaction per batch, updating
   `recollect_entities`, per-entity-type tables, the `recollect_messages` view,
   the immutable `recollect_feed_log` audit table, and `recollect_feed_cursor`
   in the same transaction.
2. **Bitemporal snapshot export (`Pg_projector`)**: consumes
   `GET /v1/reconstruct` and emits DDL + idempotent upserts for a point-in-time
   `(known_at, valid_at)` snapshot.

## Continuous `/v1/replay` feed

From the repository root, with `recollectd` serving on port 7420:

- **One-shot delta batch** (cron/scripts/testing — writes `batch-<from>-<to>.sql`
  into `--sql-dir` or emits SQL to stdout when neither `--sql-dir` nor `--out`
  is set):

```sh
dune exec applications/postgres/recollect_project.exe -- \
  --url http://127.0.0.1:7420 \
  --once --limit 256 \
  --sql-dir /tmp/recollect_sql_batches \
  --feed-cursor /tmp/recollect_feed_cursor.json
```

- **Continuous follow loop** (polls every `--poll-ms`, default `500` ms, or
  pipes transactional batches directly to `psql`):

```sh
dune exec applications/postgres/recollect_project.exe -- \
  --url http://127.0.0.1:7420 \
  --follow --poll-ms 500 --limit 256 \
  --feed-cursor /tmp/recollect_feed_cursor.json | psql "$DATABASE_URL"
```

- **Drop-and-rebuild from LSN `0`** (proving PostgreSQL is a 100% droppable and
  rebuildable view of UFS committed history):

```sh
dune exec applications/postgres/recollect_project.exe -- \
  --url http://127.0.0.1:7420 \
  --rebuild --limit 256 \
  --out /tmp/recollect_rebuild.sql \
  --feed-cursor /tmp/recollect_feed_cursor.json
```

Each delta transaction enforces lineage/stream continuity and strictly
monotonic LSNs (`WHERE recollect_entities.lsn < EXCLUDED.lsn` and
`WHERE recollect_feed_cursor.last_lsn < EXCLUDED.last_lsn`), handles
`Live`, `Tombstone`, and `Retract` frames, and advances `recollect_feed_cursor`
inside the same `BEGIN; ... COMMIT;` block as the row mutations.

```sh
# Pipe continuous delta SQL directly into psql with automatic reconnect backoff:
DATABASE_URL=postgres://user:pass@localhost/app \
  RECOLLECT_PROJECT=_build/default/applications/postgres/recollect_project.exe \
  uf exec -- applications/postgres/apply_feed.sh
```

## Export a point-in-time snapshot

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
