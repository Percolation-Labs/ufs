# Scheduled Backup/Restore Drills and Bitemporal Segment Retention

**Status:** shipped in pure OCaml 5 stdlib (zero new opam deps):
- **Automated backup & point-in-time restore drills:** `lib/backup_drill.{mli,ml}` exports sealed segments + active tail + checkpoint into a BLAKE2B-256-sealed `backup.manifest`, preserves `Omitted` erasure frames verbatim, and verifies clean restores + historical `(known_at, valid_at)` hash probes (`recollect_export --backup-drill --restore-to DIR`).
- **Explicit bitemporal retention floor (`min_retained_lsn`) & safe GC planning:** `lib/retention.{mli,ml}` computes the exact safe watermark (`min(verified_backup_lsn, checkpoint_lsn, raft_compacted_lsn, policy_cutoff)`), persists CRC32C-checked `retention.rcl`, returns HTTP `410 Gone` (`outcome: "limited"`) on `/v1/reconstruct` and `/v1/entity` below `min_retained_lsn`, and warns on retractions targeting evicted LSNs (`recollect_export --retention-max-segments N --retention-max-bytes B`).
- **Verified by:** `test/test_backup_retention.ml` and `test/test_prod_hardening_e2e.ml`.

## Problem and benefit

Recollect ships `Cold_exporter` (manifest-bound NDJSON and Arrow IPC export of
sealed segments), `Checkpoint` (CRC32C-checked bitemporal checkpoints), and
`Omitted` payload erasure frames. Two operational lifecycle gaps remain before
running long-lived multi-year stores:

1. **Unverified backup-to-restore loop:** An exported segment manifest is not
   proof of recoverability until a scheduled drill restores it into a clean
   store, verifies the `BLAKE2B-256` digest, and confirms point-in-time
   reconstruction at historical `(known_at, valid_at)` coordinates.
2. **Unbounded sealed-segment growth:** Without retention and garbage-collection
   policies, sealed `RCL1` segments accumulate forever on local NVMe/EBS even
   after cold archival to S3.

## Possible approach

1. **Automated backup & restore drill CLI/CronJob:**
   - Extend `recollect_export` (or a small `recollect_raft backup` / `restore`
     subcommand) to upload verified sealed-segment manifests + `Checkpoint`
     artifacts to object storage and run an automated restore-and-verify check
     into a scratch directory, reporting RPO (last verified manifest LSN) and
     restore duration as OTel metrics.
2. **Explicit retention boundary (`min_retained_lsn`) & GC:**
   - Define a cluster-replicated retention policy (by age or byte cap) that only
     evicts sealed segments strictly below both the latest verified backup
     watermark and the Raft snapshot/compaction index.
   - Persist `min_retained_lsn` in `Disk_meta` so every historical read below
     that boundary returns `Checkpoint.Limited { reason; min_retained_lsn }`
     rather than fabricating empty state.
   - Preserve `Omitted` erasure records across cold exports and replicas so
     restoring a backup never resurrects erased payloads.

## Costs and open questions

- **Bitemporal SLA hazard:** Deleting an old sealed segment can drop an
  open-ended assertion (`valid_to_ms = None`) that is still live today unless a
  base `Checkpoint` at or above the evicted LSN carries that assertion forward
  (or active open-ended frames are compacted into a carry-forward base segment).
- **Retractions targeting evicted LSNs:** A later `Retract target_lsn` referencing
  a pruned segment must produce an explicit coverage warning rather than silently
  behaving as a no-op.
- **Multi-replica coordination:** Retention eviction must never prune a segment
  still needed to stream a Raft snapshot to a lagging voter without falling back
  to cold object storage or a fresh base snapshot.

## Revisit when

Revisit when a real Recollect deployment approaches local PVC capacity or adopts
a formal RPO/RTO compliance SLA requiring automated restore drills. Start with
the offline backup-and-restore verification script before introducing segment
deletion. No implementation is scheduled by this proposal.
