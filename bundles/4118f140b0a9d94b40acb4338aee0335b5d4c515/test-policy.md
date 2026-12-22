# Test policy: guards that earn their place

Rationale: [surface engineering theory](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/readme.md) SE-12, SE-16 and SE-18. The ladder, admission rule and test classes adapt the owner's draft *A Theory of Tests* (Percolate, December 2026; unconfirmed, under trial). Language tools are chosen in each language policy.

## Why tests exist

A test is written after the behaviour it checks, so the code passes it on day one. Its lasting value is to stop a requirement being lost when the code is edited later.

Most regressions remove a line that looked incidental but carried a promise nobody wrote down. Write the promise down first; the test is its checker.

## Rules at a glance

| Clause | Rule |
| --- | --- |
| TEST-1 | Write the requirement where an editor sees it. |
| TEST-2 | Use the cheapest guard that can hold the requirement. |
| TEST-3 | A permanent test meets three conditions. |
| TEST-4 | Prefer relations over examples. |
| TEST-5 | Conditions arrive as data. |
| TEST-6 | Tests guard the code; data checks guard the world. |
| TEST-7 | Write the tests that are usually missing. |
| TEST-8 | Do not add redundant tests; remove them by measurement. |
| TEST-9 | Keep some tests outside the permanent suite. |

## Write the requirement where an editor sees it (TEST-1)

State each guarded requirement on the owning interface: the `.mli`, the docstring of a public function or model, a contract file, or a promise file. Name the clause in the test that checks it.

A test without a stated requirement is a guess about what might break.

## Use the cheapest guard that can hold the requirement (TEST-2)

From cheapest to most expensive:

1. **Types.** Promote value rules to types where the language allows: a timestamp that carries its zone, a non-empty list, a non-negative amount. Parse once at the edge; the type carries the proof onward.
2. **Contracts.** The typed shape of an edge between surfaces, including who may call what. A contract makes wiring tests unnecessary.
3. **Declared requirements.** What a function must survive, stated on it: timeout, retry, duplicate request, partial write.
4. **Promises.** Rules over time that types cannot express, such as isolation or one charge per order. Each names an owner, the data it guards and a checker over recorded histories.
5. **Example tests.** Hand-written cases, used only when nothing above fits.

## A permanent test meets three conditions (TEST-3)

- It guards a stated requirement (TEST-1).
- Nothing cheaper on the ladder already guards it.
- A small mutation of the code under test makes it fail. Show this once when adding the test; it need not have caught a real bug.

A passing test, especially one written by an agent, proves little until the third condition is shown.

## Prefer relations over examples (TEST-4)

Types cannot express relations, and a refactor can break one while every type still checks. Prefer:

- fast path against a slow reference;
- encode then decode returns the input;
- parts of a split sum to the whole;
- running twice equals running once;
- merge order does not matter;
- new code reads old data.

Generate the inputs (property testing) when the relation spans many cases.

## Conditions arrive as data (TEST-5)

Model the outside world as values passed in: a gateway's ok, declined or unknown answer; a timeout; a clock reading; a crash point.

Then an integration test splits into one test per side, each checked against the shared contract, and every outcome is covered rather than the one that happened to be staged.

Keep true integration tests for properties that only emerge when real sides run together; write them as promise checkers over recorded histories.

## Tests guard the code; data checks guard the world (TEST-6)

Tests protect logic when the code changes. Changes in the world (a partner sends local times, a new country, a swapped library) are caught by checks in the running system at the edge where data enters.

Check once, as early as possible. A downstream module re-checking the same value means the edge is not trusted. A frozen fixture is one sample of the world, not coverage of it.

## Write the tests that are usually missing (TEST-7)

For every promise a module carries, check something guards it. Common gaps:

- failure in flight (timeout halfway, partial write, retry after partial write);
- concurrency on one record;
- boundaries (empty, huge, at the limit);
- old data read by new code;
- the error a user actually sees;
- handling of non-fatal errors the system already signalled, where catastrophic failures concentrate.

## Do not add redundant tests; remove them by measurement (TEST-8)

Do not add:

- echo tests that restate the code;
- the same behaviour at several layers;
- pins on details no caller depends on (log text, field order, an exception nothing catches);
- shape tests the type checker covers;
- wiring tests through mocks that a contract covers;
- unread golden snapshots.

Before deleting an existing test, measure: a test whose mutation kills are all killed by other tests is redundant. Deleting tests is a reviewed change with that evidence attached.

## Outside the permanent suite (TEST-9)

- **Characterisation tests** pin old behaviour for a refactor and are deleted after it.
- **Runnable examples** are documentation.
- **Smoke tests** show the system starts; report them separately and do not count them as protection.
- **Flaky tests:** quarantine a flaky test at once, then fix or delete it.

### Volatile tests (idea under trial, not yet policy)

The owner's draft *A Theory of Tests* (Percolate, December 2026; unconfirmed) proposes volatile tests; projects may trial them explicitly.

1. Before changing a function, the agent writes a test stating its contract and the intended change: what must stay the same and what is meant to differ. It runs against the old code and the new.
2. Once the change is made, the code documents the contract (types, signature, docstring, `.mli` or promise file).
3. On commit the volatile test is removed, or kept and always marked skipped as a record of the transition; a kept one never runs and never counts as protection.
4. The commit then checks only that the contract the test stated is written in the code; for example, each assertion names a clause and every named clause appears on the owning interface.

Unlike a characterisation test, which pins whatever old code does, a volatile test leaves documentation behind; a kept file is a skipped record, not a guard.

## Where each check runs

Each check names its clock (see [fast feedback](surface-policy.md#fast-feedback-at-the-right-boundary-se-feedback-1)).

- Types, contracts and affected unit and relation tests run on push.
- Promise checkers under many seeds, mutation runs and long-running lifecycle tests run on the trunk or the full-surface clock.

When an escaped defect shows a cheaper, earlier check would have caught it, add that check at the earliest reliable clock and name the promise or contract that failed.

## Tools by language

| Language | Relations | Mutation | Types and contracts |
|---|---|---|---|
| Python | Hypothesis | mutmut | strict mypy or Pyright; Pydantic at edges; Protocols |
| OCaml | QCheck | mutaml where it fits | sealed `.mli` signatures |
| TypeScript | fast-check | StrykerJS | `strict` tsc; schema validation at edges |

These are working-policy expectations; bb does not run tests, mutation tools or checkers.
