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
| Replication | Fence and recover old ownership before publishing a new epoch; reconcile partial tails; repair only an authoritative committed extent |

Candidate node operations are `Append`, `Read`, `GetKey`, `Fence`, `Seal` and
`FetchSegment`. The small operation set is a design constraint, not a substitute
for their failure contracts. Transport messages for membership and recovery must
be specified separately; do not hide them behind an arbitrary six-RPC claim.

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

The destination is one Raft-replicated state machine. Every UFS node runs the
same implementation and can become leader. Exactly one leader orders writes in
an epoch; the committed Raft log is the sole authority for append order and
commitment. A minority partition cannot acknowledge writes. Do not combine Raft
with the current custom quorum-append protocol or a second coordinator journal.

An append proposal contains the complete canonical UFS input, including its
stable request ID, schema, author, read basis, temporal interval and references.
Raft orders that command. Each node applies committed commands in log order to
the UFS record store. Application is idempotent by request ID, so a retry after
leader loss returns the original result or reports a payload conflict. A write
is acknowledged only after the command is committed and the serving leader has
durably applied it. Other nodes may apply later; they cannot expose an
uncommitted command. Linearizable reads pass through a Raft read barrier.

Raft term and index identify consensus history; UFS lineage, stream and LSN
identify record history. The mapping is explicit and durable. Recovery replays
committed commands not yet applied. Per-node Raft metadata and log storage are
durable before responses that depend on them. UFS state-machine snapshots carry
the last included Raft index and term plus the exact committed record state.
Followers install and verify snapshots before discarding covered Raft log
entries. Snapshot, replay and retry must preserve the same canonical UFS bytes,
request identities and temporal answers.

The destination supports safe Raft membership changes. Each node configuration
names stable IDs and failure-domain placement. Initial local acceptance uses a
fixed five-node configuration; it does not invent a second membership protocol.
Membership changes follow Raft's quorum-intersection procedure, one accepted
configuration transition at a time. A node cannot join as a voter until it has
caught up from the committed log or a verified snapshot.

There is no standalone coordinator journal. Leadership, term, committed index,
append order, restart and recovery all follow one Raft history. The existing
fixed-coordinator/peer-quorum implementation is a migration source only and is
removed from the serving path after the replacement passes the shared UFS
contract and failure suite.

### Consensus boundary and implementation path

UFS owns one narrow consensus contract: propose a canonical append, report the
committed application result, expose leadership/read-barrier outcomes, and
create or install snapshots. The record API and UFS HTTP handlers do not depend
on Raft internals. This is a module boundary for one implementation, not a
runtime plugin framework or a permanent choice between consensus engines.

The production target is an OCaml implementation of the Raft protocol. Use the
Raft paper and the maintained etcd Raft implementation as protocol references,
not as an additional production authority. Port behavior from the protocol
specification; do not transliterate implementation code. The same deterministic
traces and observable contract cases must run against the reference and UFS
implementation. Preserve attribution and license notices if any source code or
test vectors are reused.

Implementation proceeds from pure transitions to durable storage and transport,
then to the UFS state-machine adapter. The first deployment has five statically
configured local processes and exercises leader election, quorum loss, leader
crash, ambiguous retry, restart, snapshot installation and compaction. The
protocol boundary already includes safe membership change so static membership
does not force a redesign. Kubernetes is a packaging and failure-domain layer
over this same five-node service after the local contract passes; it must not
add its own coordinator or consensus protocol.

### Kubernetes process deployment (UFS-K8S-1)

A single-replica StatefulSet mounts one retained persistent volume for its store.
The process must listen on an explicitly selected pod interface; local use keeps
loopback as its default. A ClusterIP service, resource limits and health probes
support installation. Network exposure and authentication remain deployment
responsibilities; the local recipe uses port-forwarding.

Pod replacement on the same volume preserves acknowledged records and retries.
A kind cluster demonstrates this process lifecycle, not replicated durability,
node-loss survival or backup. Scaling the store above one replica is forbidden
until a separate replication contract exists. Recipes use explicit contexts and
an isolated kubeconfig and explain the destructive scope of cluster cleanup.

Replication preserves that contract. Define ensemble membership, quorum
intersection, ownership epochs, persisted fencing, recovery of partial writes and
membership transitions before placement optimization. A partition's number of
nodes alone does not determine its authority: two nodes can hold two replicas of
a three-replica ensemble. Name which writer can gather which acknowledgements and
what fencing makes an older writer unable to commit.

Use an established consensus implementation where suitable. Metadata agreement
remains a correctness obligation even when data bytes use a separate path.
Gossip may inform placement and liveness; it cannot establish authoritative write
ownership or committed extent. Repair requires an authoritative seal and declared
failure-domain policy. Load-aware placement, automatic repair and cold-tier
scheduling layer on these contracts rather than widening the first disk milestone.

## Evidence and budgets

Publish throughput/latency measurements with hardware, record sizes, batch policy,
concurrency, durability policy and fault conditions. Set recovery budgets against
explicit surviving-replica/backup assumptions. Distinguish model outcomes, real
process/disk tests and deployment measurements. The board carries the acceptance
and evidence for each implementation slice.
