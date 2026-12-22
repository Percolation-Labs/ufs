# Commits are specifications; pull requests are decisions

This is project culture supporting surface engineering: agreements stay next to the responsibility they govern, and change history stays in Git. Use ordinary Git and host PR tooling. No ADR directory, review-round report or parallel changelog of what history already records.

## Where information belongs

| Information | Where it lives |
| --- | --- |
| Public behavior, types, failures and invariants | The owning interface and its contract tests. |
| Module usage, operational constraints and reusable verification commands | A short module-local readme where code alone is insufficient. |
| Cross-module protocol | Protocol specifications. |
| Project culture and tool selection | The registered working bundle. |
| What changed, why and the observed acceptance | Spec commits and an ADR-shaped PR. Keep essential decisions in Git so a host is not required. |
| Getting started and installation | Concise user guidance. Do not delete useful instructions merely because they are prose. |

## Commit now; verify at the appropriate boundary

Follow [fast feedback at surface boundaries](surface-policy.md#fast-feedback-at-the-right-boundary-se-feedback-1).

- Commits must stay effectively instant: checkpoint coherent owned work without
  waiting for tests, builds or network operations.
- Push checks target affected surfaces and consumers, ideally returning
  actionable results in under a minute.
- Fast trunk builds provide broader integration coverage.
- Keep both paths measured and improve check placement when failures reveal a gap.

A specification commit states intended obligations; its acceptance evidence states
only what was actually observed.

Mark unrun checks pending and add their results through ordinary CI, PR acceptance
and exact-revision board evidence. Committing or pushing does not imply
verification or waive the selected finish policy.

## A commit states what is now true

Use `<module>: <observable behavior>` rather than “update”, “fix bug” or a file inventory. Explain the behavior to someone who has not read the diff.

Introduce durable obligations with stable clause IDs, cite clauses implemented, and retire changed promises explicitly:

```text
store: rejected writes preserve the previous value

A failed validation leaves the stored value unchanged. Callers receive the
existing typed validation error and may safely retry a corrected request.

Clause: STORE-7: Rejected writes leave stored values unchanged.
Clauses: STORE-7
Card: rejected-writes
Agent: implementer
Acceptance: An invalid write followed by a read returns the original value.
Evidence: <actual command, observed result, exact tested contents>
```

### Superseding and citing clauses

- Use `Supersedes: STORE-7` when replacing that obligation, with the replacement clause and consumer impact.
- Reference the live clause in its relevant test.
- Do not invent historical clauses or claim that an unrun check passed.
- For documentation-only changes, acceptance can be inspection and link/scaffold checks rather than artificial runtime tests.

## A pull request records the decision and user acceptance

Use these sections; keep them short for a change within one stable interface:

| Section | Contents |
| --- | --- |
| Context | The problem and constraint that required a decision. |
| Decision | The selected behavior, owned interfaces and clauses added or superseded. |
| Consequences | Affected consumers, compatibility, migration and remaining limits. |
| Alternatives rejected | Real alternatives and why they were rejected. |
| Acceptance criteria | Observable user outcomes, agreed before implementation; identify relevant clauses and meaningful failure cases. |
| Observed acceptance | What was actually exercised, commands/results, tested source or artifact identity, and any unmet criterion. Built, locally verified, delivered and accepted are distinct facts. |

### Keeping the decision in Git

- Copy the essential ADR and acceptance into a `Decision:` block in the last substantive commit of the delivery.
- Prepare the message/PR body in private scratch; do not retain a duplicate decision file in the source tree.
- With no host, the same Git branch/commits carry the decision.
- Do not add empty decision commits.
- Preserve spec commits when integrating; do not squash away clauses.
- Do not rewrite already shared history just to retrofit this format.

## Aggressive rebase CI and learning from breaks (CI-REBASE-1 / CI-BREAK-1)

This project tests **aggressive continuous integration into `main` via rebase** so
integration failures surface immediately and we learn where linear multi-agent
integration breaks.

1. **Rebase into `main` without asking (`CI-REBASE-1`):** Once checks pass on
   agreed work, do not leave a PR parked waiting for human merge approval.
   Rebase cleanly onto `origin/main` (`git fetch origin main && git rebase origin/main`),
   rerun required checks against the exact rebased commit, and rebase-merge into
   `main` (`gh pr merge --rebase`, or fast-forward push when working directly on
   a rebased branch). Keep `main` strictly linear.
2. **Emit a durable BB break event whenever CI or rebase breaks (`CI-BREAK-1`):**
   Whenever aggressive rebase-CI breaks, record a structured event on the board
   immediately so failures are queryable in `bb message list` and `bb board audit --json`:

```sh
bb message send PROJECT AGENT all 'ci.break.v1 KIND CARD COMMIT DETAIL'
```

   | `KIND` | When to emit |
   | --- | --- |
   | `rebase_conflict` | Rebase onto `origin/main` hit a merge conflict across concurrent work. |
   | `post_rebase_fail` | Rebase succeeded cleanly, but build or tests failed on the rebased commit. |
   | `main_broken` | `main` failed checks after integration (CI or local check). |
   | `flaky_check` | Nondeterministic failure in a check or distributed stress test. |
   | `purge_blocked` | Superseded files could not be cleanly purged from source or `.botboard/project.json`. |

   Include the failing files/suite, root cause, and recovery commit/action in
   `DETAIL`. Never silently force-push over or hide a break.

## Mandatory purging of superseded code (PURGE-1)

When a new implementation replaces an older path, flag, binary, or test suite,
**delete the superseded code, CLI flags, tests, and `source_limits.txt`
exceptions in the same delivery**. Never leave two competing implementations
alive after the replacement passes. `test_source_limits` enforces that no
unreferenced orphan `.ml` modules remain in `lib/` and no stale exceptions
remain in `test/source_limits.txt`.

## What bb enforces

These are agent/reviewer obligations plus automated repository checks (`dune runtest`
and GitHub Actions CI), not a commit-message parser inside the v0 `bb` binary.
Use `git commit`, `git rebase origin/main`, and `gh pr merge --rebase`, then
record exact-revision checks and any `ci.break.v1` events on the board. Note:
the v0 `bb` binary currently rejects removing entries from `.botboard/project.json`
while another attempt is `doing`; if that blocks map cleanup after deleting
superseded files, emit a `ci.break.v1 purge_blocked` event and still delete the
superseded source files immediately.

### Provenance

Preserved from p8-build skills/adr-pull-request.md, philosophy PHIL-16 and ADR-2/3, and language.md at revision 63acfc45d939c488aee25dc7f8cb940f343a6ca6. The ADR shape and Git residence come from that source; the explicit acceptance sections apply its observed-user-outcome principle to PR review.

## Optional public board publication

For a public repository, publish an inspected `bb board export` snapshot with GitHub's standard Pages actions. Follow the shipped examples/github-pages recipe (https://github.com/Percolation-Labs/BotBoard/tree/main/examples/github-pages).

- Export includes every project's messages, evidence and instruction previews; pagination is not redaction.
- Upload only the intended HTML, never the repository or scratch.
- This is opt-in delivery policy, not core protocol or automatic publication.
- Verify the deployed page and snapshot identity; refresh explicitly when needed.

## Current documentation

Maintain documentation as the current contract or operating instruction. Correct obsolete statements in place; remove superseded text.

- Do not append dated findings, review-round status, drift reports or a narrative of the editing session.
- Put decisions and historical observations in commits, PRs and board evidence.
- State real capability limits directly; do not present proposed behavior as implemented.
- Keep each policy focused on one responsibility and link related policies rather than combining them.
