# Recollect System Elements & Module Contracts

This document defines the architectural schematic, module boundaries, invariants, and delivery increments for **Recollect (UFS)** before implementation begins (`plan.v1`).

## 1. Schematic Overview

```text
  UF Handlers / Agents / Producers
               │
               ▼ (direct append, E=3 Qw=3 Qa=2, LAC piggybacked)
  ┌─────────────────────────────────────────────────────────────────┐
  │                     recollect peer mesh                         │
  │                                                                 │
  │   Peer 1 (Voter) ◄──► Peer 2 (Voter) ◄──► Peer 3 (Voter)        │
  │   [Segment + Keydir]  [Segment + Keydir]  [Segment + Keydir]    │
  │   [SWIM Appetite]     [SWIM Appetite]     [SWIM Appetite]       │
  │   [Meta Ring 1/3]     [Meta Ring 2/3]     [Meta Ring 3/3]       │
  │                                  ▲                              │
  │                                  │ autonomous FetchSegment      │
  │                           Peer 4 (Standby)                      │
  └──────────────────────────────────┼──────────────────────────────┘
                                     ▼ (prune by min/max valid + fold)
  ┌─────────────────────────────────────────────────────────────────┐
  │        lib/reconstruct.ml — Time-t Relational & Graph Views     │
  │   Reconstruct(known_at, valid_at) → Tables + Causal DAG         │
  └─────────────────────────────────────────────────────────────────┘
```

## 2. System Elements & Ownership

| Element | Files | Owner | Invariants & Contracts |
| --- | --- | --- | --- |
| **Docs & Monograph** | `readme.md`, `docs/*` | `you` | Explains remit, strategic subtraction, historical lessons, bitemporality, and failure physics. |
| **Integrity & Frames** | `lib/crc.ml`, `lib/frame.ml` | `you` | Every frame is immutable, carries `epoch`, `lsn`, `prev_key_lsn`, `rev`, `commit_ts_ms`, `valid_from_ms`, `valid_to_ms`, typed `refs[]`, `LIVE | TOMBSTONE | OMITTED`, and chained CRC32C (`prev_frame_crc`). |
| **Segment Engine** | `lib/segment.ml` | `you` | Enforces monotonic `lsn`, rejects writes when `fenced` or `epoch < seg.epoch`, and produces an immutable sealed trailer containing `(min_valid_ms, max_valid_ms, first_lsn, last_lsn, digest)` on `Seal`. |
| **6-RPC Storage Peer** | `lib/node.ml` | `ada` (review) | Implements `Append`, `Read`, `GetKey`, `Fence`, `Seal`, `FetchSegment`; maintains O(1) Bitcask keydir and O(k) `prev_key_lsn` walk; exposes SWIM appetite score (`free_pct`, `fsync_us`) and deterministic fault hooks (`Crashed`, `Slow_fsync`). |
| **3-Node Quorum & Meta Ring** | `lib/cluster.ml` | `you` | Implements 4-op CAS metadata store (`get`, `cas`, `list`), parallel quorum writes (`E=3, Qw=3, Qa=2`), `LAC` piggybacking, quorum `Fence` blocking zombie sequencers, and autonomous `FetchSegment` repair with digest verification. |
| **Time-*t* Reconstructor** | `lib/reconstruct.ml` | `ada` (review) | Prunes sealed segments via `(min_valid_ms, max_valid_ms)` and `first_lsn <= known_at`, folds frames deterministically into a relational snapshot true at `(known_at, valid_at)`, builds the causal graph from `refs[]`, and detects stale decisions referencing superseded revisions. |
| **v0.00001 Spike & Tests** | `bin/recollect_spike.ml`, `test/test_recollect.ml` | `ben` (verify) | Exercises all 6 scenarios deterministically: bitemporal writes, time-*t* reconstruction (`known=102` vs `known=now`), causal staleness, gray failure (200 ms slow disk), node crash mid-stream, zombie fencing, and digest-verified peer repair. |

## 3. Core Safety & Failure Invariants

1. **No torn or uncommitted reads:** `Read` never returns frames past the sequencer's piggybacked `lac`.
2. **Zombie writers are fenced:** Once a quorum (`>= Qa`) of an ensemble executes `Fence(seg_id, old_epoch)`, any late append from `old_epoch` is deterministically rejected with `Error (Fenced _)`.
3. **Bitemporal non-mutation:** Retroactive corrections append a new revision with `prev_key_lsn` pointing to the prior frame; prior `(known_at, valid_at)` reconstructions remain bitwise reproducible forever.
4. **Tail-latency immunity (`Qa=2 of 3`):** A single slow (`Slow_fsync 200ms`) or crashed peer never blocks write acknowledgement or increases effective quorum commit latency beyond the second-fastest peer.
5. **Cryptographic repair:** `FetchSegment` verifies the sealed digest before a repairing peer marks the segment active.

## 4. Initial PR / Commit Progression

1. **PR 1 — Foundation & Schematic:** `readme.md`, `docs/recollect-architecture.html`, `docs/system-elements.md`, `docs/culture.md`, BotBoard config & schematic (`plan.v1` agreed before code).
2. **PR 2 — Storage Primitives (`crc`, `frame`, `segment`):** Chained CRCs, bitemporal frame envelope, typed causal refs, and segment fencing/sealing with bitemporal bounds.
3. **PR 3 — 6-RPC Peer Node (`node`):** Bitcask keydir, O(k) history walk, SWIM appetite scoring, and deterministic fault-injection hooks.
4. **PR 4 — 3-Node Quorum & Time-*t* Reconstructor (`cluster`, `reconstruct`):** Embedded metadata CAS, `E=3, Qw=3, Qa=2` writes, zombie fencing, autonomous repair, relational time-*t* reconstruction, and causal graph staleness detection.
5. **PR 5 — v0.00001 3-Node Spike & Test Suite (`bin/`, `test/`):** Runnable `recollect_spike` CLI simulation, deterministic test suite (`dune runtest`), and BotBoard verification checks.
