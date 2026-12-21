# Language policy selection

Read the policy for the language of the surface you are changing:

- [Python](python-policy.md): validated data, protocols, docstrings, tools and packaging.
- [OCaml](ocaml-policy.md) covers project structure, public signatures, dependency checks and behavioral tests.
- [TypeScript](typescript-policy.md): strict types, runtime validation and dependency checks.

Each policy is project-editable. A configured bundle applies to future attempts; active attempts retain their pinned revision. The bb client stores instructions and reported evidence; it does not run language tools or attest their results.

Rationale: [theory](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/readme.md) SE-2 (shared interface rules), SE-6 (small units) and SE-16 (caps as tolerances, scoped exceptions).

## Shared interface rules

### Define the interface first

- Define public inputs, outputs, errors, invariants and effects before dividing provider and consumer work.
- Consumers use published interfaces, not private implementations.
- Declare interface files, dependencies and check obligations in surfaces.json.
- Put acceptance on the card and acquire file and contract claims for interface changes.

### Use established tools and the right checks

Use established ecosystem tools and standard configuration files. Pin the development environment.

Use the same check definitions locally and in CI, selecting affected surfaces and consumers according to [the fast-feedback policy](surface-policy.md#fast-feedback-at-the-right-boundary-se-feedback-1). Do not put the full suite on the commit path.

- Prove relevant rejection cases before claiming a gate works.
- Complexity scores supplement boundary review; they do not prove semantic independence.
- Decide which tests to add, keep or remove with [the test policy](test-policy.md): write the requirement first and guard it with the cheapest rung that holds it.

### Record what was observed

Record actual commands, configuration, exact source revisions and outcomes in bb evidence and commit/PR acceptance. A configured check, a local pass and a remote CI pass are separate observations. Skipped checks are not passes.

## Small, separable units for parallel work

Small files are a coordination requirement. Give each file one coherent responsibility and an identifiable owner; expose a narrow interface so another agent can implement a consumer without editing the provider.

Split independent responsibilities into separate files before distributing work. Avoid shared utility dumping grounds and central dispatch files that make unrelated agents contend for the same edit surface.

### Default caps

| Measure | Cap |
| --- | --- |
| Physical lines per hand-maintained source file | 300 |
| Physical lines per function/method | 40 |
| Cyclomatic complexity, where the selected language tool measures it | 10 |

Physical lines include comments and blank lines; function spans include their body and nested definitions.

These are maxima, not targets or optional review prompts. Low complexity does not excuse an oversized file, and short files do not prove independent ownership.

### Splitting and exceptions

Split at meaningful interface boundaries before exceeding a cap; do not compress formatting or scatter fragments to satisfy a number. Put project-specific thresholds in normal tool configuration.

A narrowly scoped exception must name the file/function, responsible owner, rationale and compensating check in its owning contract or card before delivery. There is no blanket exemption for tests or generated-looking code. Generated output needs a named generator and separate review of its source.

### Enforcing the caps

Enforce measurable caps with established language tools in local checks and CI. Do not equate statement count with function lines or a formatter with a size checker.

Where no checker is selected, measure and record the cap check explicitly before delivery; it is still a policy requirement. The bb client does not enforce code caps, and its current OCaml CI has no automatic file/function-length gate.

## Exceptions and other languages

- Put each language's rules in its own policy file and link it here. Keep shared rules here once.
- Name an exception's scope, owner, reason and compensating check in the owning contract or card; do not weaken a global gate to complete one task.
- Use the language's existing tools instead of adding language branches to bb.
