# Surface engineering: culture, topology and contracts

A surface is every way something crosses a responsibility boundary. Module imports are one part of it. This policy preserves the P8 classification rather than reducing surface engineering to an import DAG.

Rationale: [surface engineering theory](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/readme.md). Topology and ownership derive from SE-1 to SE-4, culture from SE-15, enforcement from SE-16, and fast feedback from SE-13 and SE-14.

## 1. Culture governs the whole project

Culture covers style, formatting, naming and vocabulary, design language, toolchain choices and environment conventions. These are shared expectations selected by the project's manifesto and working bundle. They are not ordinary nodes or edges in the system schematic.

A breach is a culture fault, judged against the relevant policy and normal language tools.

- A formatter failure is not an illegal import.
- A lowercase-filename convention is not a dependency edge.
- Detailed language rules and checker choices belong in the separate language policies selected by language-policy.md, not in the bb core.

A policy file still has a file owner and change history. That storage responsibility does not turn every module's agreement with the policy into an architectural edge.

## 2. Topology describes crossings

| Element | Meaning |
| --- | --- |
| Module | A named responsibility that owns files, interfaces and shared things. It is not necessarily a folder or one process. |
| Arrow | A module uses another module's code through its published interface; import/run dependencies have direction. |
| Shared thing | A named boundary resource: type, ref, file, setting, environment variable or command. Identify it by kind and name, such as `ref botboard` or `type RequestContext`. |
| Owner | Exactly one module is responsible for a shared thing's contract. Modules own; agents temporarily hold work or resources. |
| Resource edge | A module reads, writes or runs a named shared thing. Record the operation, not merely that two names are connected. |
| Typed flow | One module hands another a value of a shared/global type. Its direction and carried type matter; it is not just another import arrow. |
| Crossing | An observed place where code or an operational action reaches across a boundary. An undeclared observed crossing is a topology hole. |
| Aspect | A cross-cutting capability, such as logging or a clock, supplied to multiple modules. It remains a capability with a contract, ownership and effects, not a reason to permit hidden coupling. |

### Aspects

P8 allowed aspects to be supplied without drawing an ordinary import arrow to every consumer. Preserve that distinction as a project-level schematic convention. Do not erase their types, resource use, data flows or behavioral contracts.

BotBoard's current v0 diagram has no aspect-exemption metadata and shows explicit module uses; it must not silently grant an exemption.

### Private detail

Things used only inside one module are private implementation details, unless the module intentionally publishes them. Do not inflate the topology with every local variable, SQL statement or helper.

Conversely, a shared Git ref, deployment setting or command does not stop being a surface because there is no source-code import.

## 3. Contracts define the crossing's meaning

An interface states operations, inputs, outputs, failures, invariants, effects and compatibility expectations. A signature alone does not establish behavior. Separate an architectural edge (who may use what) from its contract (what that use means).

### One definition per shared type

A shared type has one authoritative typed definition and owner. Consumers use that definition or generated bindings/codecs; JSON is an encoding, not an excuse for independently handwritten competing contracts.

P8 prescribed one types module and generated code for every side. BotBoard preserves the single-definition requirement while letting project policy select native shared definitions or generated bindings. Language-specific mechanisms remain in language-policy.md.

### Contracts beyond functions

| Crossing | Its contract includes |
| --- | --- |
| Ref | Permitted writers and update semantics. |
| File | Format and lifecycle. |
| Setting/env | Meaning, defaults, validation and readers. |
| Command | Inputs, outputs, exit status and effects. |
| Typed flow | Producer/consumer expectations and error behavior. |

These need review just as much as a function signature.

The P8 soft contracts—philosophy, language/vocabulary and design language—belong to culture. They are not absent merely because they are not drawn as interface edges.

## 4. Classify before distributing work

Ask in this order:

1. Is this a project-wide convention? Put it in the selected culture policy; do not manufacture an architectural edge for it.
2. Does it cross a responsibility boundary? Name the module, shared thing or typed flow, its owner, permitted users and contract.
3. Is it wholly internal to one owner? Keep it private; test behavior without exposing implementation detail as a public agreement.
4. What can the change affect? Name consumers and shared operational resources, including crossings a language import analyzer cannot see.

A choice can have two distinct facets. Do not collapse those facets into one category:

| Culture facet | Topology facet |
| --- | --- |
| Selecting a toolchain | A project-owned command's invocation/output contract |
| Selecting an environment convention | The meaning and readers of a particular shared environment variable |
| Selecting a naming style | Renaming an exported field is an interface change |

## 5. Authority and impact are separate dimensions

Keep permitted surface, held surface and impact surface distinct:

- **Permission** is the allowed module scope.
- **Holding** is the current accepted attempt's file/contract responsibility.
- **Impact** includes consumers, shared resources and behavior beyond the edited files.

An import grants no write authority. Culture compliance grants no contract claim. Passing a type checker does not establish semantic independence.

For concurrent interface changes, use interface-workflow.md: requests, current-holder review, exact projected contracts, parallel consumer adoption, actual Git publication and real-provider verification. Apply the same reasoning to a shared command, setting, ref or data-flow contract.

V0's claim kinds remain only file and contract; do not invent unsupported `ref` or `env` claim commands.

## 6. Reuse the ecosystem for enforcement

Use normal formatters, linters, static type checkers, complexity checks, dependency analyzers and test/build tools wherever they cover the selected policy. Configure them in the project's standard files, pin development dependencies and run the same commands locally and in CI. Do not write a bb-specific analyzer for a rule an established tool already checks.

Choose checks for their support of small comprehensible responsibilities, explicit interfaces and safe composition—not a collection of fashionable scores.

- Complexity thresholds are project policy; a low score is not proof of a good boundary.
- Exceptions name their scope, reason, owner and compensating check.
- Do not weaken a whole project's gate to finish one card.

Every claimed gate needs an observed negative case. Report culture faults, contract/topology faults, missing coverage and authority faults distinctly.

Record actual outcomes for exact contents in bb; a message saying “lint passed” is not a substitute for running it. No language tool proves every dynamic resource crossing, runtime ordering or effect.

## Fast feedback at the right boundary (SE-FEEDBACK-1)

Feedback latency is part of surface engineering. Keep parallel workers moving and
catch errors at the earliest boundary with enough context to diagnose them.

- **Commits** are immediate checkpoints of coherent, owned changes. Do not make
  `git commit` wait for builds, test suites, network checks or agent review. Keep
  hooks out of that critical path, except a local ownership check such as
  `bb guard`, which reads the board ref without network and protects work that
  cannot be recovered. A commit is not a claim that checks passed.
- **On push**, select fast checks using the changed surfaces and their affected
  consumers: types, import boundaries and relevant behavioral contracts. Target
  less than one minute from push to an actionable result, preferably seconds;
  include queue and setup time. A filename-only selection is insufficient for
  shared interfaces, settings, toolchains and other cross-cutting changes.
- **Trunk builds** check the integrated system and catch interactions missed by
  local selection. Keep them fast too: use the existing build tool's incremental
  work, caching and parallelism. Set and measure a project-specific latency budget.
  Unknown impact widens coverage; speed is not a reason to silently skip it.
- **Turn failures into learning:** identify the violated contract and responsible
  surface, fix the cause, and add the smallest useful regression check at the
  earliest reliable stage. Preserve integration coverage where it adds evidence.
  Repeated slow checks are a design problem to address, not a reason to move all
  checks onto every commit.

### Clocks

Each check belongs to one clock, and the clocks run at different speeds:

| Clock | When | Budget | Typical checks |
|---|---|---|---|
| Commit | every `git commit` | instant | ownership guard only |
| Push | every push | under a minute | types, import boundaries, affected contracts, unit and relation tests |
| Trunk | every integration | minutes | whole build, integration and promise checkers on a few seeds |
| Full surface | scheduled, e.g. daily | hours | every public surface, promise checkers on many seeds, mutation runs, long-running lifecycle tests |

A check moves to an earlier clock when an escaped defect shows it would have
caught the defect cheaply there. See [test policy](test-policy.md) for which
checks earn a place at all.

### Configuration and reporting

Keep check selection and timing in normal project/CI configuration. Report the
exact revision, selected coverage, result and elapsed time; distinguish pending
checks from passed ones.

Longer suites may run separately with explicit scope and ownership, without
disguising incomplete required verification as success. See
[delivery policy](delivery-policy.md) for how this fits commit and PR evidence.

### Optimistic trunk (hypothesis under trial, not yet policy)

The owner's draft *Double-Clicking on Surface Engineering* (Percolate, December
2026; unconfirmed) proposes the following. Projects may trial it explicitly;
do not treat it as agreed policy until trial evidence is accepted.

- Commits reach the trunk optimistically, with the push check for the surface
  they changed. Heavier clocks follow and may open follow-up changes with
  hindsight. Hard gates stay only for what cannot be undone: lost work, two
  holders of one surface, a broken published contract.
- Measure how long a break stays exposed, not how often the trunk breaks. The
  allowed repair window shrinks with the number of surfaces that depend on the
  broken one.
- Limit drift: the trunk may run only a set distance ahead of the last passing
  full-surface run.
- The trunk coordinates; a separate stable ref ships. A commit is promoted to
  stable after it survives a set number of full-surface runs, with the previous
  stable kept as the fallback. Trust comes from survival, not from one green run.
- Each escaped defect gets one question: which surface edge or promise was
  missing or misplaced? Track escapes per surface; a surface that keeps leaking
  is split or gains a promise.

### What bb does not do

These are configurable working-policy expectations; bb does not run checks or
provide automatic impact selection, timing enforcement or learning machinery.

## 7. Theory, policy, representation and enforcement

The theory above is preserved in full. The selected bundle makes it working policy.

### What v0 represents

V0 stores exact file ownership, card scope, cooperative file/contract claims, messages, checkpoints and evidence. Its optional surfaces.json format 1 displays module uses, interface paths, clauses and check names.

It does not represent typed flows or the complete type/ref/file/setting/env/command topology as first-class nodes, and it does not automatically enforce these policies.

### Covering the gap

Until those records exist, document the missing crossings in a project-owned surface inventory, identify their actual check or review coverage, and label the module DAG as a partial view.

Do not put unknown keys into format 1 and imply that the client accepted a richer schema. The broader representation remains a specified gap, not a reason to discard the classification.

## Provenance

Preserved from p8-build commit 63acfc45d939c488aee25dc7f8cb940f343a6ca6:

- .p8/contracts/philosophy.md PHIL-27 (all crossings), PHIL-28 (single typed definitions), PHIL-48 (culture);
- .p8/contracts/language.md schematic/soft-contract vocabulary;
- .p8/schematic.json topology description;
- core/src/contract/crossings.mli (ownership, holes, private detail and limits of name-based analysis).

The language glossary calls itself a draft; the philosophy records supervisor sign-off. This policy restates the classifications so agents need no P8 checkout.

## Agreements and history

Follow delivery-policy.md: commit messages specify behavior and clauses; PRs record ADR decisions and observed user acceptance. Keep current contracts by their owning interfaces. Do not maintain parallel decision files or chronological review reports.
