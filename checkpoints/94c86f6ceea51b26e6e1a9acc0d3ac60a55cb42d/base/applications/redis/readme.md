# Redis Protocol Adapter (Placeholder — TODO)

This folder reserves the optional **RESP2/RESP3 protocol adapter** (`applications/redis`) on top of Recollect's `Disk_store` and `Reconstruct` core so standard Redis clients (`redis-cli`, `redis-py`, `ioredis`, `go-redis`) can connect to Recollect with zero custom SDKs.

## Planned Scope

- **Wire protocol:** Minimal pure-OCaml RESP2/RESP3 TCP server sharing the same `Disk_store` + `Reconstruct` core as `recollectd`.
- **Key namespace:** Flat Redis keys split on the first `:` (`sensor.temp:4` → `entity_type = "sensor.temp"`, `key = "4"`; unprefixed keys default to `entity_type = "kv"`).
- **Standard Redis subset:**
  - `GET` / `MGET` / `EXISTS` → O(1) committed `keydir` lookups
  - `SET k v [EX s | PX ms]` → durable append (`TTL` maps to half-open bitemporal `[valid_from, valid_to)`)
  - `MSET` & pipelined `SET` → batched single-`fsync` `Disk_store.append_batch`
  - `DEL` → logical `Frame.Tombstone` (history preserved)
  - `SCAN` → `Disk_store.list_keys`
  - `XADD` / `XREAD` / `XRANGE` → append-only log + `Disk_store.replay`
  - `PUBLISH` / `SUBSCRIBE` → committed-frontier notifications only
- **Recollect-native extension commands (`RCL.*`):**
  - `RCL.PUT <k> <v> REQ <request_id> [FROM ts] [TO ts] [REF edge target rev]`
  - `RCL.GETAT <k> KNOWN <lsn> VALID <ts> [REAPPEAR | SUPPRESS]`
  - `RCL.HISTORY <k> [LIMIT n]`
  - `RCL.RETRACT <target_lsn> [FROM ts] [TO ts]`
  - `RCL.RECONSTRUCT KNOWN <lsn> VALID <ts> [REAPPEAR | SUPPRESS]`
  - `RCL.VERIFY`

## Explicit Limitations & Non-Goals

To preserve `UFS-COMMIT-1` and `UFS-DURABLE-1`, this adapter deliberately refuses semantics that contradict durable bitemporal memory (returning `-ERR unsupported in Recollect`):

1. **No lossy RAM-only writes:** `SET` crosses the durability boundary (`fsync`). High write throughput relies on `MSET` or RESP pipelining into batched `fsync`s, not unbuffered volatile memory.
2. **No implicit retry idempotency on plain `SET`/`INCR`:** Standard Redis `SET` carries no `request_id`; callers requiring `UFS-COMMIT-1` idempotent retry resolution must use `RCL.PUT ... REQ <id>` (or explicit stream IDs).
3. **No full Redis data-structure zoo or server-side Lua:** Sorted sets (`ZADD`), HyperLogLog, bitmaps, and arbitrary `EVAL` in-place mutations are out of scope.
4. **No silent `FLUSHALL` physical wipe:** Logical `DEL` preserves history; physical deletion must go through Recollect's explicit retention and coordinated purge policy.
5. **TTL expiration is bitemporal, not immediate physical erasure:** Expired keys return `nil` on `GET` just like Redis, while historical `RCL.GETAT` queries can still recall them until retention compacts them out.
