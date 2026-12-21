# Write-once keys

**Status:** exploratory.

## Problem and benefit

Physical records are immutable, but a logical entity key can acquire new
revisions. Some applications may need the store itself to enforce write-once
semantics for individual observations, assertions or artifacts. Application-only
checks can race or be bypassed by another writer.

## Possible approach

Consider a fixed policy per entity type:

```ocaml
type write_policy = Revisioned | Write_once
```

`Revisioned` would permit new revisions while preserving earlier records.
`Write_once` would permit the first committed write to a key and reject further
modifications. Scope the key by the store's normal stream and entity-type identity.
Neither policy would permit in-place mutation of a physical record.

An identical request retry would return its original receipt. A different request
ID would be rejected once the key is occupied, even if its payload is identical.
Admission and commitment would share an atomic boundary so concurrent creators
cannot both win. The policy and occupied-key identity would survive restart,
replay and replication. Callers could not override policy on each write.

An alternative is to keep the revisioned core and represent each immutable
assertion with a separate key, linking corrections to their originals. That may
be sufficient without a new storage policy, though it does not enforce write-once
behavior against other writers.

## Costs and open questions

- Does write-once prohibit only a second stored revision, or also changes to an
  interpreted view through retractions, tombstones or references from other keys?
  The smaller initial guarantee would prohibit further revisions; it must not be
  presented as an unchanging logical truth. Decide this before implementation.
- Where is the authoritative entity-type policy declared and persisted? How are
  existing keys treated when adopting it? Avoid policy switching in an initial
  version.
- Retention and deletion are separate concerns. Removing records must not silently
  free an occupied write-once key for reuse; retaining that identity has a cost.
- Every admission path must enforce the same rule, including batches, peer writes
  and recovery. UF typed declarations should expose the policy without becoming
  its enforcement authority.

## Revisit when

Revisit after the core pruning pass if a concrete application needs enforced
write-once keys. First agree correction and retention semantics, then assess a
small implementation with checks for concurrent creation, identical retries,
conflicting writes and restart/replay. No implementation is scheduled by this
proposal.
