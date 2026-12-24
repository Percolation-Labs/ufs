# Recollect engineering culture

## Scope and language

Use OCaml for the protocol model, deterministic projectors and adapters. Keep
side effects behind narrow interfaces. Explicit result types describe expected
failures; distinguish rejected operations from outcomes that are not yet known.

Reuse an established library or tool by default. Record a concrete reason before owning
a replacement, especially for consensus, storage formats or operational tooling.
No dependency count justifies a weaker durability contract.

## Boundaries before mechanisms

Follow [system elements](system-elements.md). Storage owns committed records;
projectors own interpretation; UFD owns judgment and action. A caller cannot
mutate a provider's private records to bypass its checks. Publish `.mli` contracts
before runtime integration, including failures, cursor scope and replay rules.

Keep independently owned responsibilities separate, with at most 300 lines per
source file and 40 per function unless a scoped exception names its owner,
reason and compensating check. The file limit is enforced by a test; each
exception is a line in `test/source_limits.txt` naming the file, its ceiling,
owner and reason, and a file may not grow past its recorded ceiling. Shared-file
contention is a design signal: agree
a small interface and split independent responsibilities rather than bypassing
claims or coordinating repeated edits to a large dispatcher.

## Evidence at the right boundary

Verification reports distinguish simulated behavior from measured behavior. Algebraic
types help express invariants; they do not prove the distributed protocol.
Numeric latency inputs cannot substantiate a performance claim. A shared hash
table cannot substantiate replicated consensus.

Start with a deterministic pure model, then check its adapter against real file
I/O, process death and restart. Later network simulation must explicitly schedule
messages, loss, duplication, partitions and crash/restart state; boolean fault
flags alone do not cover those failures. Each invariant needs a counterexample
that its check would reject. Failed or ambiguous appends and their retries are
first-class cases, not only successful writes followed by node failure.

Record the exact revision, command, observed outcome and coverage limits on the
board. Prefer the smallest useful checks; do not add tests that restate constants
or derived expectations. Where a surface has a finite parameter space—CLI flags,
HTTP routes and methods, query parameters, auth surfaces, and documented flags
or endpoints—test the permutation matrix up front as an automated gauge rather
than relying on hand-picked happy paths; invalid, partial, boundary, and
out-of-sync documented parameters should fail in CI before they reach a user.
Performance reports name hardware, workload, batch size,
acknowledgement policy and failure conditions. Recovery claims state assumptions
about surviving durable replicas and completed backups.

## Coordination and delivery

Use lowercase filenames and the existing shared tree. Claim cards and files,
preserve other workers' changes, and use normal Git. Commit durable contracts
beside their interfaces; put decisions and observed evidence in commits and board
records. Completing a simulation card does not complete a production invariant.

Do not silently replace BotBoard's Git backend or UF's existing job/topic semantics.
Any integration must preserve their public contracts and identify its migration
boundary separately. Runtime consumers must not require Python.

## Documentation is the destination

The README, architecture and interface documents describe the intended system
and its contracts. Put one brief work-in-progress notice in the README. Do not
turn documentation into a status ledger, change log, before/after account or
list of implemented and missing features. Use normative design language rather
than presenting targets as measured results.

Board cards carry gaps, defects, dependencies and acceptance. Commits carry
decisions, changes and exact-revision verification. Revise the design in place
when the destination changes; Git preserves the previous design.
