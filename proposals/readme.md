# Exploratory proposals

Keep ideas here when we have not decided whether to pursue them. A proposal is
not an implementation commitment or part of the agreed architecture.

Use one short, descriptively named Markdown file per idea. Include:

- **Status:** exploratory, accepted or declined.
- **Problem and benefit:** who would use it and why it might matter.
- **Possible approach:** the smallest useful version and alternatives.
- **Costs and open questions:** what could make it unsuitable or more complex.
- **Revisit when:** evidence or conditions that would justify evaluation.

Create a BotBoard card when we choose to evaluate or implement an idea. Evaluation
can end in rejection or deferral. If accepted, link the decision and work card,
then update the owning contracts and architecture documents. Keep discussion in
the proposal or board messages; Git preserves revisions without a change log.

## Ideas

- [Write-once keys](write-once-keys.md): should an entity type allow further
  revisions, or reject every new write after the first committed record?
- [Typed vector similarity index](vector-similarity-index.md): should UF OCaml
  types declare embedded text fields (`[@embed]`) so agents can use distributed
  likeness search to find seed nodes for iterated `/v1/graph` traversal?
  *(Tier 1 v0 accepted and shipped.)*
- [Production OIDC/JWKS auth, live revocation, and Raft peer mTLS](production-auth-and-mtls.md):
  asymmetric OIDC `RS256` verification, live grant revocation, and infrastructure
  vs. in-binary peer mTLS (Phases 2–3 of `docs/raft-security-grants-design.md`).
- [Vector scale Tier 1.5 compaction and Tier 2 segment IVF sidecars](vector-tier2-and-compaction.md):
  binary `vectors.rcl` framing, superseded-vector compaction, and S3-backed
  segment IVF/SPFresh sidecars past ~250K–500K live records.
- [Scheduled backup/restore drills and bitemporal segment retention](backup-restore-and-retention.md):
  automated `Cold_exporter` S3 restore verification and `min_retained_lsn`
  segment GC policies preserving `Omitted` frames.
- [Multi-Raft stream sharding and UF ergonomic polish](multi-raft-sharding.md):
  cell-based routing proxy vs. multi-Raft groups for horizontal tenant scale,
  plus UF `[@embed]` PPX metadata and `source_limits.txt` cleanup.
