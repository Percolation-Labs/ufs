# OCaml policy

Apply the [shared interface rules and size caps](language-policy.md). These are
editable project defaults. Dune and the compiler enforce only the checks the
project configures. bb stores the agreement, claims and reported evidence.

Rationale: [OCaml theory](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/ocaml.md). ML-1 and ML-3 derive from TML-4, ML-2 from TML-1, TML-2 and TML-5, and ML-4 from TML-6 and TML-7.

| Clause | Rule |
| --- | --- |
| ML-1 | Plan the boundaries first. |
| ML-2 | Agree on the public API. |
| ML-3 | Make dependencies checkable. |
| ML-4 | Verify the promise. |

## Plan the boundaries first (ML-1)

Sketch the user journey and dependency arrows before naming directories.
For each crossing, identify the provider, consumers, public signature, owned
state, permitted effects, failure cases and a check that could disprove the
agreement.

Record the approved dependencies and interface paths in surfaces.json
and map owned files, including dune files, in the project configuration.

### Choosing a layout

- Keep small, cohesive libraries flat.
- Introduce a directory when it gives a responsibility a clear home.
- Use a separate wrapped Dune library when that responsibility needs its own
  dependencies, consumers or compilation boundary.

A multi-adapter service might use this layout.

| Location | Responsibility | Direct project dependencies |
| --- | --- | --- |
| lib/core/ | Types, invariants, pure decisions | None |
| lib/http/ | Request parsing and response mapping | core |
| lib/store/ | Persistence adapter | core |
| bin/ | Configure, wire dependencies, start and stop processes | Only the libraries each executable needs |
| examples/ | Sample applications using the public API | Selected libraries |
| test/ | Contract and integration consumers | Surfaces under test |

### Layout notes

- Several single-file entrypoints can share bin/ with disjoint `(modules ...)`
  lists.
- Move reusable handlers, protocol translation and stateful logic into
  libraries. Keep example business rules out of reusable framework libraries.
- Use [qualified subdirectories](https://dune.readthedocs.io/en/stable/reference/dune/include_subdirs.html)
  for nested names inside one library. They share its dependencies. An existing
  unqualified group has one flat module namespace.
- Avoid reorganizing unrelated code to fit the example.

## Agree on the public API (ML-2)

### Signatures

Give each public module a small .mli. Document units, preconditions, ordering,
ownership, effects, typed errors and recovery where relevant.

- Use abstract types and checked constructors for invariants.
- Use variants and exhaustive matches for expected failures.
- Keep unexpected exceptions distinguishable.

### Effects at the edges

- Keep clocks, storage and networking at the edges. Pass functions or modules
  explicitly.
- Avoid I/O on library initialization.
- Validate external values before constructing domain values.
- Release resources on failure and cancellation.

### Restricting what a library exposes

Prefer the default [wrapped library](https://dune.readthedocs.io/en/stable/reference/dune/library.html).
When only part of a library is public, define its root .ml and .mli explicitly.

For example, a library named core can expose `module Api = Api` in both
core.ml and core.mli, with api.mli defining the allowed calls. Omit Storage
from the root. Mark implementation modules with `(private_modules storage)`
where appropriate.

That field alone can leave Core.Storage accessible to another library in the
workspace. Compile a consumer to check the actual API.

### Coordinating signature changes

Under [interface coordination](interface-workflow.md), the holder pins the
signature and behavior examples before parallel implementation. A helper
can own tests on a separate card.

- Compile consumers against the agreed signature, then run the same relevant
  cases against the integrated provider.
- Review changed signatures with all consumers, including examples and tools.

See [OCaml modules and abstract types](https://ocaml.org/docs/modules) and
[Dune's executable and library walkthrough](https://dune.readthedocs.io/en/stable/tutorials/developing-with-dune/structure.html).

## Make dependencies checkable (ML-3)

### Direct dependencies only

List direct dependencies in each stanza. For new multi-library projects,
enable the following in dune-project after checking the supported compiler
matrix. For existing projects, first identify accidental transitive imports
and add only the direct dependencies that belong in the approved graph.

```lisp
(lang dune 3.11)
(implicit_transitive_deps false)
```

Keep the project's own compatible language version. With this setting a
consumer listing only http cannot ordinarily refer to Core.Api through http.
Review deliberate re-exports.

OCaml 5.2+ supports hidden include paths that improve this check. See
[Dune's compatibility notes](https://dune.readthedocs.io/en/stable/reference/dune-project/implicit_transitive_deps.html).

### Require signatures

For a library in which every implementation must have a signature, enable
[warning 70](https://ocaml.org/manual/5.4/comp.html) as an error (OCaml 4.13+).
Scope it to the library. It includes internal implementation files too.
Keep the standard flags and avoid blanket warning suppression.

```lisp
(library
 (name core)
 (private_modules storage)
 (flags
  (:standard -w +70 -warn-error +70)))
```

### Forbid a library

For a process that must never link a particular library, use the executable's
[forbidden_libraries](https://dune.readthedocs.io/en/stable/reference/dune/executable.html)
field. This example keeps storage out of a client even through an adapter.

```lisp
(executable
 (name client)
 (libraries http)
 (forbidden_libraries store))
```

### Compare with the schematic

An explicit dependency can still violate the schematic. Inspect
`dune describe workspace --with-deps` and compare library requirements and
module dependencies with the approved edges.

- For scripted inspection pin the Dune version and request
  `--lang=0.1 --format=sexp` on supported versions.
- Review additions to libraries, re-exports and build flags like API changes.
- The report does not infer runtime calls, shared files or business ownership.

## Verify the promise (ML-4)

Pin the OCaml switch, Dune and ocamlformat versions for reproducible checks.
Keep formatter settings in .ocamlformat. Use the same commands locally and
in CI. Start with the affected consumer and broaden before delivery.

| Check | What to exercise |
| --- | --- |
| `dune build bin/client.exe` | Substitute the actual target. Compile a caller using only the intended public API. |
| `dune build @all` | Build implementations, signatures, consumers and examples in the workspace. |
| `dune build @fmt` | Check configured formatting without promotion. [dune fmt](https://dune.readthedocs.io/en/stable/reference/aliases/fmt.html) rewrites files. Use it only on owned edits. |
| `dune runtest` | Run actual test aliases. Confirm the intended cases ran. Include success, rejection and recovery through the real boundary. |

### Tests

Use a small Dune test executable or [Alcotest](https://opam.ocaml.org/packages/alcotest/)
for examples and [QCheck](https://opam.ocaml.org/packages/qcheck-alcotest/)
for generated invariants when useful.

For an API, exercise the real transport, round-trip codecs and verify rejected
requests preserve state. Keep expected errors specific enough that an unrelated
failure cannot count as a pass.

### Prove each guard

Validate each claimed guard in a disposable test fixture:

1. First build a legal caller.
2. Change one thing at a time and check the diagnostic. Examples include
   access to Core.Storage through the restricted root, an undeclared transitive
   import, a removed required .mli and an indirectly linked forbidden library.
3. Then return a wrong value of the correct type. Compilation should succeed and
   a behavioral test should fail.
4. Restore the good fixture and verify it passes.

### Record the evidence

Record the exact commit, versions, checks, outcomes and missing coverage on
the card. Use `bb check record` for observed checks.

Keep the shared physical line and complexity limits explicit. Neither the
formatter nor Dune measures them. Measure manually and record the review where
tooling is absent.
