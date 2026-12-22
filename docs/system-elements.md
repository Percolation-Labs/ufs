# Recollect system elements and contracts

UFS-DESIGN-1 defines the destination: a general bitemporal record engine with
durable, attributable records, reproducible versioned interpretations, and
application judgment kept outside storage. Agentic memory, audit, entity
history and change feeds are applications of one contract. It specifies obligations
at each boundary; implementation work and evidence belong on the board.

## Responsibility and dependency direction

```text
UF typed operations and access policy
    │ append / committed replay
    ▼
UFS record store ── committed records + cursor ──► versioned projector
    │                                                  │
    │ segments, durable metadata, recovery               ├─ relational view
    │                                                  ├─ evidence graph
    │                                                  └─ changed references
    │                                                       │
    │                                                       ▼
    ◄──────────── new record (cites, declares basis) ─── application policy
```

| Boundary | Owns | Must not own |
| --- | --- | --- |
| Record store | Framing, stream identity, retry identity, durable acknowledgement, committed positions, recovery and retention boundaries | Business interpretation, decision validity or automatic action |
| Projector | Versioned deterministic folds, temporal resolution, derived indexes, checkpoints and provenance | Advancing storage commitment or mutating source history |
| Application (UFD, agents, services) | Relevance of a changed reference, reconsideration policy, decisions and action authorization | Rewriting cited records or placing its judgment in storage or projector code |
| UF adapter | Typed operations, generated codecs, protocol exposure and authorization | A duplicate storage, retry or workflow state machine |
| Replication adapter | Ordered ownership epochs, quorum recovery, membership and repair | Bypassing the record-store visibility contract |

Physical storage indexes locate records; projector indexes represent an
interpretation. Separate their formats, lifecycles and rebuild rules. A graph
of references need not be a DAG unless the application imposes that invariant.
BotBoard retains Git as its authority; consuming its exported records creates
no new backend requirement for the coordination protocol.

## Interface boundaries

Publish small `.mli` contracts and keep mutable representation private. These
responsibilities define the boundary; they do not require one file per operation.

| Responsibility | Interface obligations |
| --- | --- |
| Frame / codec | Unambiguous versioned encoding; stream and type identity; schema identity; author; request identity; valid interval; revision references; declared read basis; integrity validation |
| Segment / disk adapter | Append and sync ordering; bounded recovery scan; immutable seal; explicit durable metadata; no publication before the required durability boundary |
| Commit / retry authority | Allocate positions; distinguish committed, rejected and unresolved outcomes; recover retry identity and committed frontier |
| Read / replay | Return only committed records through a bound cursor; retain the preceding committed key revision while a later append is unresolved |
| Projector | Fold an ordered committed input at `(known_at, valid_at)` under explicit schema/projector versions; expose reproducibility inputs with the result |
| Replication | Single Raft-replicated log behind the pure OCaml sans-I/O surface [lib/raft_core.mli](../lib/raft_core.mli) (`Raft_core.S`, backed initially by `tikv/raft-rs` `RawNode`), `PreVote`/`CheckQuorum`, linearizable `ReadIndex` barriers, atomic apply-to-`Disk_meta` checkpointing, streaming segment snapshots, and safe membership changes |

Peer consensus transport carries framed, checksummed Raft messages (`PreVote`,
`RequestVote`, `AppendEntries`, `InstallSnapshot`, `ReadIndex`, `TimeoutNow`)
over a dedicated peer port separate from client HTTP. Framing, message size
limits, TLS/authentication boundaries, and membership transitions are part of
this contract rather than hidden behind ad hoc storage RPCs.

## Committed visibility and retry identity (UFS-COMMIT-1)

A locally appended record is not necessarily committed. All read paths—point
lookup, history, reconstruction, export, repair and checkpoints—must respect the
same durable committed frontier. A scalar LAC (last confirmed position) is valid
only within its declared stream/epoch; it is not a cluster-wide clock.

An append returns one of three semantic outcomes:

- **Committed:** the receipt identifies the record and durable position under the
  declared single-node or replicated acknowledgement policy.
- **Rejected:** a definitive refusal establishes that this operation will not
  later be published as a committed record.
- **Unresolved:** a timeout or quorum shortfall may have left durable copies.
  Resolve by retry identity/recovery; do not report this as a definitive rejection.

A request identity binds to one payload and one resolved outcome. An identical
retry must resolve consistently; different contents under the same identity must
conflict. A position with an unresolved tail must not be reused for unrelated
contents. Recovery establishes a contiguous committed prefix before exposing it;
choosing the longest local replica is insufficient.

Sealing, copying a segment or rebuilding a key directory cannot promote an
uncommitted tail. Visibility and retry metadata must survive the failure model,
not only reside in a coordinator's memory.

## Record provenance (UFS-PROV-1)

Every record carries three provenance terms alongside its payload:

- **Schema identity** names the versioned schema that interprets the payload,
  for example `uf.topic:orders@3`. Storage treats it as opaque, nonempty text and
  never parses the payload. Two records under one schema identity must be
  decodable by one codec; a changed payload shape takes a new identity.
- **Author** names the principal that asserted the record, for example a UF
  namespace and subscription or an agent identity. Storage records the author
  the writer declares. A deployment with authentication binds the declared
  author to the authenticated principal at its adapter and refuses a mismatch;
  storage alone does not prove authorship.
- **Read basis** is the cursor vector the writer had observed when it formed
  the record: for each stream it read, the lineage, stream, epoch and committed
  LSN. An empty basis states that the writer declared none, not that it read
  nothing. Reconstructing a stream at its basis cursor reproduces what that
  writer could have seen there, including records it saw but did not cite.

Schema identity and author are required for every new append. They are part
of retry identity: the same request identity with a different schema, author
or basis conflicts. Frames written before these terms existed remain readable
and verifiable; they report an empty schema, an empty author and an undeclared
basis, and must not be presented as attributed.

## Temporal interpretation (UFS-TIME-1)

Knowledge position records when an assertion entered the committed record.
Valid time states the domain interval to which it applies. Wall-clock timestamps
are metadata; ordering follows the storage contract and must not depend on clock
monotonicity alone.

The entity projector uses half-open valid intervals `[from, to)` and an explicit
policy for overlap, supersession, tombstones and retractions. A partial-interval
correction affects only that interval; the applicable earlier assertion remains
outside it. A bounded tombstone suppresses a row only over its interval. An
explicit retraction identifies the assertion it retracts; whether an earlier
assertion becomes applicable follows the projector policy. Ambiguous conflicts
must be resolved deterministically or returned explicitly, never silently depend
on segment enumeration order.

The same committed input, requested coordinates, schema interpretation and
projector version must reproduce the same result. Cross-stream reconstruction
requires a declared cursor vector and consistency policy; a scalar LSN cannot
identify a global snapshot. A reconstruction therefore covers exactly one
lineage and stream, and `known_at` is a committed LSN of that stream; input
from any other stream is refused, not merged. References identify their stream,
entity and revision. A reference to a record in another stream is reported as
outside the reconstruction's coverage, never as unavailable or unchanged.
Missing retained history or unavailable reference targets must be explicit.

A projector version identifies the projection code, not a caller's label. It
combines a declared projector name with a digest of the projector sources fixed
at build time, so two builds that interpret records differently cannot claim
the same version. Checkpoints and materializations from another version are
rebuilt, not reused.

## References and application judgment (UFS-EVIDENCE-1)

Any record may cite others: a decision its evidence, a correction its subject,
a summary its sources, an agent's plan the observations it used. A projector
reports each cited target as changed, retracted, unavailable, outside retention
or outside its coverage. These are neutral observations about a source record
and its reference. The application that consumes them decides relevance and
whether to reconsider, supersede or leave the citing record unchanged; that
policy lives in the application, not in the storage library or projector.
A historical view preserves what a writer could see at its read basis; later
records do not rewrite that view.

A state derived from assertions is not proof of the external world. Keep the
schema, projection rules, cursor, policy version and evidence references with
results intended for audit. UF wire compatibility and historical storage/projection
compatibility require separate checks even when IDs come from one type definition.

## Checkpoints, retention and materialization (UFS-VIEW-1)

A checkpoint names its source lineage, cursor or cursor vector, schema/projector
version, and temporal coverage. A present-state checkpoint alone cannot answer
arbitrary historical valid-time queries. Reconstruction uses it only when those
coordinates and versions are compatible, then folds the necessary committed delta.

Pruning bounds must conservatively cover all contributing intervals and effects,
including open-ended assertions and retractions. Do not infer an interval's upper
bound from the largest `valid_from`. Benchmark pruning on stated workloads; no
fixed skip percentage belongs in the contract.

Retention declares which historical queries remain answerable. Omission happens
before persistence and is represented explicitly; omitted content is not losslessly
recoverable. Deleting data must include replicas, indexes, snapshots and archives.

Erasure of a committed payload keeps the record's position and integrity. The
frame chain binds each payload through its checksum, not its bytes, so an
erasure replaces payload bytes in a new segment generation while the header,
payload checksum and chain remain verifiable; the erased record then reports
its payload as unavailable, with the erasure's own authored record as its
reason. No operation may rewrite headers, positions or other records, and no
reconstruction may present an erased payload as present.
A historical result that needs removed data returns a coverage limitation rather
than fabricated completeness.

The [PostgreSQL application example](../applications/postgres/readme.md) and other
materializations consume committed replay independently, outside the storage core.
They keep a durable cursor and publish a view with its interpretation version.
An application advances its applied cursor only after the destination transaction
commits. An export cursor records file generation, not destination commitment.
Convergence verification reads the destination; checking the source snapshot
alone establishes no destination guarantee.
Projection outages can consume storage capacity: admission/backpressure and
capacity limits remain part of the design. Archival RPO follows the last completed,
verified durable backup—not the interval at which segments are merely sealed.

Format roles are separated by tier:

- **Active record segments (`RCL1`):** pure OCaml length-prefixed row frames with
  chained CRC32C, `fsync` group-commit ordering, byte-offset key lookup, and exact
  torn-tail truncation on crash recovery.
- **Fast checkpoints & zero-copy query interchange:** Arrow IPC (`Stream` /
  `Feather v2`) when interoperating with external columnar engines (such as DuckDB)
  without linking C++ libraries into the core OCaml write path.
- **Cold archival & BI interop:** Apache Parquet (or next-generation columnar
  formats such as Vortex) strictly as an asynchronous derived export, never on the
  write or crash-recovery path.

## Durability and replication (UFS-DURABLE-1)

Establish the single-node disk contract first: canonical framing, bounded records,
sync ordering, durable commit/retry state, tail recovery and restart behavior.
A reproducible acceptance journey records evidence and a decision, appends a
retroactive correction, kills the process, then recovers both historical views
and retries without duplication. Model checking supplements real adapter tests.

### Writable store ownership (UFS-OWNER-1)

A writable store holds exclusive ownership of its canonical data directory from
before metadata access until close. A second handle or process, including one
using a path alias, must be refused before it can modify data. Process death
releases ownership; a persistent lock file is never removed to bypass a holder.
The lock adapter exposes an abstract acquire/release handle. Disk-store open
releases it on every failure; close releases it exactly once.

### Committed recovery boundary (UFS-RECOVER-1)

Durable metadata names both the committed LSN and committed segment byte extent.
Append ordering is segment write and sync, atomic metadata publication and
parent-directory sync, then in-memory publication and acknowledgement. An
ambiguous persistence failure fences the handle until reopen; close must not
replace durable metadata with an older in-memory frontier.

Recovery validates the entire recorded committed extent before modifying any
file. Corrupt or missing committed bytes cause an explicit error and preserve
the original files. Only bytes beyond the durable boundary may be discarded as
an uncertain tail; they must not be silently promoted into committed state.
The I/O, metadata codec and recovery scan have separate narrow interfaces.

A legacy log without a recorded byte boundary can be imported only after full
validation. An invalid legacy tail requires explicit recovery from preserved
bytes; automatic truncation cannot establish which records were acknowledged.
Stop all legacy writers before migration; older binaries do not participate in
this ownership or frontier protocol and must not reopen upgraded stores.
The metadata format must identify this compatibility boundary. Additional sync
costs belong in measurements, not in an assumed throughput guarantee.

### Segment rolling and derived exports

Rolling bounds the size of an active segment; it does not weaken batch commitment.
The durable frontier names every committed segment extent. Recovery validates
all of them before discarding uncertain tails. Sealed indexes are derived data:
their bounds must be conservative, and unbounded intervals or retractions must
not be excluded from a temporal query merely to improve pruning.

An incremental secondary index retains a cursor for one open store and consumes
only committed replay after that cursor. An unchanged frontier requires no replay.
It is a projection cache, not a second source of storage truth.

Cold export consumes verified sealed segments and leaves the active segment out.
The native OCaml exporter produces NDJSON with an exact binary record encoding
alongside readable fields. JSON strings map bytes to U+0000–U+00FF; `record_hex`
preserves the authoritative binary record, including non-ASCII payloads.
An optional DuckDB/nanoarrow adapter produces Arrow
IPC; neither that executable nor its extension belongs on the append path.
Install the extension explicitly rather than downloading it during an export.
Each published export manifest binds source identity and segment digest to the
output digest. A completed manifest is the export watermark; an output file
alone is not evidence of a completed backup. Opening the source store obeys its
exclusive ownership and normal recovery rules, so an offline export must not
compete with a running writer.

### Replicated state machine (UFS-RAFT-1)

Multi-node UFS is a single Raft-replicated state machine. Every node runs the
same binary and can become leader. Exactly one leader orders writes per term;
the committed Raft log is the sole authority for append order and commitment. A
minority partition cannot acknowledge writes or serve linearizable reads. No
second coordinator journal or separate quorum-append protocol coexists with
Raft.

#### Deterministic state-machine input and identity (UFS-RAFT-2)

- **Cluster-wide lineage:** A replicated cluster has one shared `lineage`
  established at bootstrap (or in the first committed log entry), never minted
  independently per data directory. All replicas produce identical canonical
  `Frame.t` bytes, CRC chains, receipts, and temporal answers.
- **Frozen canonical commands:** Before proposal, the command freezes a
  required non-empty `request_id` (missing `request_id` is rejected in
  replicated mode rather than minted per HTTP attempt), `commit_ts_ms`,
  `valid_from_ms`, `valid_to_ms`, `entity_type`, `key`, `kind`, `schema`,
  `author`, `basis`, `refs`, and `payload`. `POST /v1/append-batch` proposes a
  single ordered batch command so batch atomicity and consensus round-trips
  match single-node semantics.
- **Atomic Raft-to-UFS mapping:** Each applied frame records the Raft term that
  committed its entry as `epoch`. The store persists `(applied_raft_index,
  applied_raft_term)` atomically inside `Disk_meta.t` (`meta.rcl`) alongside
  `committed_lsn` and `committed_bytes` in one rename-and-`fsync` boundary.
  Non-LSN Raft entries (leader no-ops, configuration transitions) and
  deterministically rejected commands advance `applied_raft_index` without
  allocating a UFS LSN. On restart, recovery replays only committed Raft
  entries above `applied_raft_index`; application is idempotent by `request_id`
  and reports a payload conflict on mismatch.
- **Deterministic admission:** Capacity and segment-rolling limits
  (`max_bytes`, `max_segment_bytes`) are uniform cluster-configured policy
  evaluated deterministically on replicated logical state so replicas cannot
  diverge on admission.

#### Client routing and linearizable reads (UFS-RAFT-3)

- **Follower write handling:** A write is acknowledged only after Raft
  commitment and durable application on the serving leader; uncommitted entries
  remain invisible everywhere. A follower either transparently forwards writes
  to the known leader or returns HTTP `503` (`unresolved`, retryable, with
  optional leader hint). Non-leader status must never return HTTP `3xx` or
  `4xx`, preserving retry contracts of HTTP consumers such as UF (which treat
  `408`, `429`, and `>= 500` as retryable and `3xx`/`4xx` as permanent errors).
- **Linearizable reads:** All read endpoints (`/v1/entity`, `/v1/history`,
  `/v1/reconstruct`, `/v1/keys`, `/v1/index`, `/v1/graph`, `/v1/replay`, and
  `/v1/verify`) pass through a consensus `ReadIndex` barrier by default: the
  leader confirms quorum (`CheckQuorum`/heartbeat) and returns a `read_index`,
  and the serving node waits until `applied_raft_index >= read_index` before
  reading `Disk_store`. On quorum loss or barrier timeout, linearizable reads
  fail with HTTP `503` rather than serving stale local state. Explicitly stale
  local reads are opt-in only.

#### Protocol safety, snapshots, and compaction (UFS-RAFT-4)

- **Safety invariants:** Consensus enables `PreVote` and `CheckQuorum` to
  prevent partitioned nodes from disrupting healthy leaders or serving stale
  authority. Safe membership changes follow Raft's quorum-intersection rules
  (non-voting learner catch-up before promotion, one transition at a time via
  single-voter or joint consensus).
- **Fail-closed WAL recovery:** Per-node Raft metadata and WAL entries are
  `fsync`-durable before any RPC response that depends on them. Missing or
  corrupt Raft metadata/WAL fails closed on startup; a node must never silently
  rejoin an active cluster as an empty voter.
- **Streaming segment-aware snapshots:** Because UFS preserves append-only
  bitemporal history, snapshots carry `(last_included_index,
  last_included_term, conf_state, cluster_lineage, committed_lsn,
  segment_manifests)` and stream immutable sealed RCL1 segments in bounded
  chunks by content digest, skipping sealed segments the follower already
  holds. A follower verifies digests and frames into a staged directory, swaps
  atomically under `Store_lock`, rebuilds in-memory indexes (`keydir`,
  `lsn_index`, `retry_table`, `Secondary_index_live`), persists the snapshot's
  `Disk_meta.t`, and only then discards covered Raft log entries. Raft log
  compaction trails `applied_raft_index` with an explicit retention window;
  retry-identity retention bounds across snapshots are explicit under
  `UFS-COMMIT-1`.

### Consensus boundary and implementation choice

UFS owns one narrow sans-I/O OCaml consensus surface, defined in
[lib/raft_core.mli](../lib/raft_core.mli) (`Raft_core.S`): inputs are
`propose`, `propose_conf_change`, `read_index`, `step`, `tick`,
`report_unreachable`, and `report_snapshot`, and outputs are `ready` batches
(`soft_state`, `hard_state`, `entries`, `snapshot`, `committed_entries`,
`messages`, `persisted_messages`, `read_states`, `must_sync`) acknowledged via
`advance`.

The boundary is designed for **implementation substitutability** without
introducing a runtime plugin framework:

- **Below `Raft_core.S` (swappable pure transition engine):** no Rust, C, FFI,
  Protobuf, socket, or `Disk_store` types cross the interface. Snapshots cross
  as metadata only (`snapshot_meta`). Any candidate engine—including a future
  pure-OCaml port—implements the same `Raft_core.S` signature and must pass the
  identical deterministic conformance and fault-injection suite.
- **Above `Raft_core.S` (permanent OCaml UFS layers):** the framed CRC32C peer
  TCP codec and transport, durable Raft WAL, `Disk_store` and `Disk_meta.t`
  checkpointing, streaming sealed-segment snapshot transfer, HTTP handlers, and
  deterministic network fault simulator remain pure OCaml and require zero
  changes if the engine behind `Raft_core.S` is replaced.

In accordance with [engineering culture](culture.md) (reuse established
consensus implementations by default rather than writing a bespoke production
consensus engine), the selected initial implementation behind `Raft_core.S` is
**`tikv/raft-rs`** (`RawNode`, sans-I/O), linked as a static Rust library
behind a private C-ABI bridge into OCaml:

- No production-ready OCaml Raft library exists (`oraft` on opam is Lwt-based
  and leaves log compaction and dynamic membership changes incomplete).
- `raft-rs` is a maintained, production-proven Rust port of `etcd/raft`
  providing `PreVote`, `CheckQuorum`, `ReadIndex`, joint consensus, and
  leadership transfer.
- Because `RawNode` is purely synchronous and sans-I/O, it introduces no second
  garbage collector and no async runtime (no Tokio or Go runtime), preserving a
  single native `recollectd` binary while OCaml retains full ownership of
  `Disk_store`, durable WAL `fsync`, transport, and deterministic fault
  simulation.
- Keeping the FFI bridge strictly private behind `Raft_core.S` preserves a
  clean path to swap in a pure-OCaml `Raft_core.S` port later, verified by the
  same conformance suite, with no caller, storage, or wire-format breakage.

Higher-level engines such as OpenRaft in a separate Rust process over a local
Unix socket were considered and rejected for this project: starting at the
lower-level `raft-rs` `RawNode` exposes explicit transitions and ready batches
while UFS keeps persistence order, transport, snapshots, and state-machine
application in its own OCaml layers. Because UFS plans an eventual pure-OCaml
port behind `Raft_core.S`, owning those OCaml layers up front produces zero
throwaway adapter work and avoids adding a second process, local IPC protocol,
Tokio runtime, and cross-process recovery handshake. This is an explicit
tradeoff—requiring a small synchronous C-ABI shim and OCaml WAL/transport
layers—and the adapter and conformance suite require real failure testing
before production use.

Peer Raft RPCs run on a dedicated TCP port separate from client HTTP, with
CRC32C-checked framing, bounded message sizes, and non-blocking / concurrent
per-peer I/O (via OCaml 5 domains/threads or an explicit event loop) so a
stalled or partitioned peer cannot head-of-line block quorum replication or HTTP
serving.

Initial local acceptance exercises a five-node local process cluster across
leader election, `PreVote`/`CheckQuorum`, quorum loss, leader crash, follower
write handling, ambiguous retry, linearizable read barriers, restart, streaming
snapshot installation, WAL compaction, and safe membership changes.

### Kubernetes process deployment (UFS-K8S-1)

Single-node deployment runs a single-replica StatefulSet mounting one retained
persistent volume for its store, listening on an explicitly selected pod
interface (local use keeps loopback as its default), with a ClusterIP service,
resource limits, and health probes. Pod replacement on the same volume
preserves acknowledged records and retries.

Replicated Kubernetes deployment packages the five-node `UFS-RAFT-1` service as
a five-replica StatefulSet with per-pod retained persistent volumes, a headless
Service for stable Raft peer identities and peer-port transport, a client
Service for HTTP traffic, and pod anti-affinity across failure domains.
Kubernetes provides packaging, stable network identity, persistent volumes, and
failure-domain placement; it adds no separate coordinator or consensus
protocol. Network exposure, TLS, and authentication remain deployment
responsibilities; local kind recipes use explicit contexts, an isolated
kubeconfig, and port-forwarding, and state the destructive scope of cluster
cleanup.

Repair, load-aware placement, and cold-tier scheduling layer on top of the
authoritative Raft log and verified snapshot/manifest contracts rather than
introducing separate gossip authority or secondary write paths.

## Evidence and budgets

Publish throughput/latency measurements with hardware, record sizes, batch policy,
concurrency, durability policy and fault conditions. Set recovery budgets against
explicit surviving-replica/backup assumptions. Distinguish model outcomes, real
process/disk tests and deployment measurements. The board carries the acceptance
and evidence for each implementation slice.
