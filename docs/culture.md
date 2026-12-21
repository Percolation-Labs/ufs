# Recollect Engineering Culture

## Language & Toolchain

- **OCaml 5 first.** All core protocol logic, bitemporal framing, quorum state machines, and simulation harnesses are written in idiomatic OCaml 5 with Dune.
- **Zero external dependencies for the core kernel.** The v0.00001 spike and deterministic simulator depend only on the OCaml standard library so builds and fault-injection runs finish in milliseconds.
- **Explicit algebraic errors.** Use `('a, error) result` with exhaustive variants (`Fenced`, `Node_down`, `Quorum_lost`, `Corrupt_crc`, `Conflict`, `Not_found`) — never swallow failures with untyped exceptions on protocol paths.

## Naming & Repository Hygiene

- Use lowercase filenames for code, documentation, policies, and artifacts (`readme.md`, `docs/system-elements.md`).
- Keep modules focused and cohesive: one system element per module with clear `.mli`-ready boundaries.
- Every commit maps cleanly to a system element and BotBoard card.

## Verification Philosophy (Simulation First)

- **No happy-path-only milestones.** Every distributed invariant (quorum tail latency, zombie fencing, bitemporal retroactive correction, digest-verified repair) must be proven under deterministic fault injection in `dune runtest`.
- **Record only observed results.** `bb check record` is logged strictly after executing the real command against the exact commit.
