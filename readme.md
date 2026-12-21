# Recollect (UFS)

**Universal Function Storage** is designed as the durable memory layer for UF and UFD:
record observations and decisions, retain corrections, and reconstruct what an
agent knew when it acted.

**Work in progress. These documents describe the target design; implementation and verification progress live on the board.**

## The boundary

| Responsibility | Owner | Contract |
| --- | --- | --- |
| Preserve records | UFS storage | Durable append, retry identity, committed cursors, ordered replay, recovery and retention limits. |
| Interpret records | Versioned projectors | Deterministic relational/graph views at `(known_at, valid_at)` under a named schema and projector version. |
| Judge and act | UFD / applications | Decide whether changed evidence matters, whether to reconsider a decision, and what action to take. |
| Expose operations | UF adapters | Typed functions and protocol/auth surfaces over those contracts; no second storage state machine. |

References preserve which evidence a decision cited. A projector may report that
an evidence revision changed; it cannot conclude that the decision is wrong.
A view is a reproducible interpretation of recorded assertions, not proof of
external-world truth. BotBoard remains a Git-backed protocol with no new backend
requirement; UFS may consume exported records or support separate applications.

## The core journey

One node, one durable append/replay contract, one evidence-to-decision example:

1. Append evidence and an agent decision that cites its revision.
2. Append a retroactive correction without changing the earlier record.
3. Kill and restart the process, recover acknowledged writes and retry safely.
4. Reconstruct both the agent's original view and a later corrected view.
5. Report changed evidence; let an application policy choose whether to act.

[PostgreSQL](applications/postgres/readme.md) is an optional application example
that consumes committed records; it is outside the UFS storage core.
Replication, placement gossip,
automatic repair, cold tiering and broad query/code generation follow a correct
single-node core. Reuse established libraries where appropriate; dependency count must not weaken
the durability contract.

## Run the simulation

Use an OCaml toolchain supporting `Digest.BLAKE256` (for example OCaml 5.4.1) and Dune
3.20 or later.

```sh
dune build
dune runtest
dune exec bin/recollect_spike.exe
```

Simulation output describes model behavior. Performance evidence requires a
measured workload on real storage and transport.

## Design and work

- [Architecture monograph](docs/recollect-architecture.html): scope, boundaries,
  illustrative temporal trace and delivery gates.
- [System elements and contracts](docs/system-elements.md): responsibility boundaries,
  interface contracts and failure semantics.
- [Engineering culture](docs/culture.md): small interfaces, reuse and evidence.

```sh
bb board status
bb studio --port 7365
```

Performance and recovery budgets must be established through reproducible
measurements under an explicit workload and failure model.
