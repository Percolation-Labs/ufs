#!/bin/sh
# Continuous UFS -> PostgreSQL feed runner.
# Pipes cursor-fenced transactional SQL from recollect_project.exe into psql.
#
# Required env:
#   DATABASE_URL         PostgreSQL connection string
# Optional env:
#   UF_RECOLLECT_URL     Recollect base URL (default: http://127.0.0.1:7420)
#   UF_RECOLLECT_TOKEN   Bearer token when Recollect auth is enabled
#   RECOLLECT_PROJECT    Path to recollect_project.exe
#   FEED_CURSOR          Local JSON cursor path (default: ./recollect_feed_cursor.json)
#   PG_SCHEMA            Target PostgreSQL schema (default: recollect)
#   POLL_MS              Poll interval in ms (default: 500)
set -eu

if [ -z "${DATABASE_URL:-}" ]; then
  echo "apply_feed.sh: DATABASE_URL must be set" >&2
  exit 2
fi

BIN="${RECOLLECT_PROJECT:-recollect_project.exe}"
CURSOR="${FEED_CURSOR:-./recollect_feed_cursor.json}"
SCHEMA="${PG_SCHEMA:-recollect}"
POLL="${POLL_MS:-500}"
BACKOFF=1
STOP=0

trap 'STOP=1' INT TERM

while [ "$STOP" -eq 0 ]; do
  if "$BIN" --follow --schema "$SCHEMA" --poll-ms "$POLL" --feed-cursor "$CURSOR" \
    | psql "$DATABASE_URL" --quiet --no-psqlrc --set ON_ERROR_STOP=1; then
    BACKOFF=1
  else
    [ "$STOP" -ne 0 ] && break
    echo "apply_feed.sh: stream interrupted, retrying in ${BACKOFF}s..." >&2
    sleep "$BACKOFF"
    if [ "$BACKOFF" -lt 16 ]; then BACKOFF=$((BACKOFF * 2)); fi
  fi
done
