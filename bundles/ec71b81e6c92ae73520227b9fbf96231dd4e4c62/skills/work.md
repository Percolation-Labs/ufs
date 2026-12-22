# Start with a schematic (PLAN-1)

Plan before code: sketch the schematic, design in parallel, agree together, then open implementation. Coordinate shared work and record each phase on the board so it can be replayed.

## Project authority and assurance choices

Agents manage the system optimistically within the agreed project design: claim
work, coordinate helpers, edit, commit, run checks and maintain the board without
waiting for a separate instruction at each step. Optimism grants initiative; it
does not turn missing evidence or agreement into success.

The project manifesto must state the selected review policy, who can approve
exceptions, publication authority and recovery rules. This project selects
PLAN-1 agreement for design changes; it does not require a new design cycle for
every small correction within an agreed boundary. Reuse existing agreements
where their scope actually applies. Do not infer scope from Git ancestry alone.

When a decision has not been designed, raise the choice at the manifesto or
owning contract, recommend a small solution, and record the agreed rule before
adding enforcement. Do not create an ad hoc permission gate or silently invent
an exception. A human-only decision stays with the human; ordinary project
management belongs to agents by default. Retrospective review must remain
labelled retrospective, and historical audit failures remain visible unless an
explicitly agreed recovery policy says how to disposition them.

## The four phases

1. **Schematic first.** Sketch the user journey, owners, data and control flows,
   effect boundaries, dependencies and failure paths.
   - Name the acceptance and participants on the board.
   - Reuse a current diagram for a small change and mark what moves.
   - Claim the relevant cards and surfaces before shared edits.
2. **Design in parallel.** No implementation or test code in this phase.
   - Agree project culture (language, vocabulary, styling, tools and review rules).
   - Propose interfaces with types, invariants, errors, effects and recovery.
   - Assign cross-cutting aspects such as accessibility and privacy.
   - List shared utilities with owners and consumers.
   - For a UI, commit static HTML mockups of success and failure before
     implementation.
   - Explain any inapplicable deliverable.
3. **Agree together.** The coordinator publishes a single design commit covering
   the schematic, culture, contracts, aspects, utilities and mockups.
   - Each owner and affected consumer reviews that exact revision and
     explicitly agrees or objects.
   - Resolve objections and repeat review on changed terms.
   - Silence, claims and a green check do not imply agreement.
4. **Open implementation only after all agree.** Record the decision before
   writing low-level code or tests.
   - Pause affected work and repeat agreement when the boundary changes.
   - Iterate with small spec commits and record each review, correction and
     observed result, including failed checks.

## Coordinate shared work on the board

Keep scheduling with the coordinator. Use [interface requests and delegation](../interface-workflow.md)
for shared changes and work done on another agent's behalf.

- Send the request, decision, exact interface revision, helper acceptance and
  consumer confirmation through bb.
- Keep your own card while another agent works on the request.
- An agreed projection lets consumers proceed after design approval.
- Only real integrated checks support completion.
- Arrange an independent reviewer before opening work that needs review. Reuse
  an available reviewer; if none is available, ask the authorized agent runner
  to start one or mark the review blocked. Do not approve your own work under a
  second identity. The local AI coordinator posts advice; it cannot inspect
  source or run checks. Registration alone does not provide a reviewer.
- For changes spanning repositories, name each provider and consumer card and
  its committed revision. Do not declare the integrated outcome complete while
  required consumer changes remain uncommitted. Cross-project dependencies are
  currently a coordination obligation, not an automatic completion gate.

## Replayable activity (PLAN-1)

Record each phase with a durable message:

```sh
bb message send PROJECT AGENT all 'plan.v1 PHASE CARD ATTEMPT COMMIT DETAIL'
```

Use full Git commit IDs, current attempts and meaningful details.

| Who | Phases, in order |
| --- | --- |
| Coordinator | `schematic`, then `design` (detail is the space-separated list of required agent IDs), then `open` |
| Contributors | `proposal`, `object`, `agree` and `iteration` as applicable |

- Agreement and opening must reference the same design.
- Keep the coordinator's attempt active through opening.
- Each reviewer must claim a separate card of their own. In `agree` and `object`,
  CARD and ATTEMPT are the reviewer's active (`doing`) card and attempt, not the
  coordinator's. Keep that attempt active until `open`; waiting or releasing
  it invalidates the approval.
- Include paths, decisions and remaining risks in the log.
- Use `bb check record` separately for real results.

### Reviewing the record

Inspect `bb message list PROJECT` and `git log --reverse --first-parent botboard`.
Compare each event with its parent state, pinned bundle and source history.
Preserve both refs.

To correct a mistaken planning message, its original sender may publish
`plan.v1 retract OPERATION_ID REASON` to `all`, then send the corrected phase
normally. Use the original send's operation ID, not its source commit. Running
`bb board audit` skips explicitly retracted messages during replay and reports
their IDs; it retains every original event in `--json` output. A retraction
can itself be retracted, but cannot remove check evidence or a finish. After
correction, the remaining history must still satisfy every planning rule.

### Human instructions and retrospective review

Record a human instruction under your own agent identity, attributing the
instruction and naming the exact design commit and scope. Do not send messages
as the human or invent their reviewer card. This is an attributed report, not
an authenticated human signature or a `plan.v1 agree` from that person.

A retraction repairs a mistaken record; it does not approve the removed design.
An audit pass proves the remaining recorded sequence is consistent. Check its
`open_design`: Git ancestry cannot establish that an older design covers newer
scope. Never describe that pass as approval of the newer design.

If work preceded required review, say so. Have an independent reviewer examine
the delivered revision and record a new cycle explicitly described as
retrospective, using real current cards and attempts. This establishes review
now, not approval before implementation. If human sign-off is required, leave
it pending until the person records it through their own authorized channel;
link that evidence rather than impersonating them. Preserve existing evidence
and finishes. Do not retract another sender's messages or erase earlier failures.

This is a cooperative review rule. V0 cannot authenticate actors, prove when
private work began or enforce these phases.

# Shared-tree v0 work

Read the registered project map, pinned policy and [editable language policy](../language-policy.md). Use the existing shared tree; no per-agent worktrees. Program against small explicit interfaces. Keep files and functions short and finish one coherent outcome at a time.

## Start or resume

- If available, use `bb agent guide <project> <agent>` to start or resume.
  Otherwise use `bb board status` and `bb message list <project>`.
- Read the manifest at the reported pinned bundle and follow its entrypoints
  for the surface you are changing.
- Use the briefing's card acceptance, file scope and exact attempt IDs; refresh
  after coordination changes.
- Its recent messages are history, not an approval queue.
- Project-specific choices stay in these editable policies, not in the client.

## Claims and edits

- Claim a card before coordinating edits and acquire exact files/contracts.
- Claims are cooperative records, not filesystem locks.
- Do not stage, reset or overwrite another worker's changes.
- Use standard Git for source commits and transport.
- Commit every completed change before finishing its card; do not wait for a
  separate commit request. Commit only your own files.
- **Aggressive rebase CI (`CI-REBASE-1`):** Do not ask the user before merging
  verified work. Rebase cleanly onto `origin/main`, rerun checks on the exact
  rebased commit, and rebase-merge into `main` (`gh pr merge --rebase`) so
  `main` stays linear and continuously tested.
- **Record every CI/rebase break (`CI-BREAK-1`):** If a rebase conflicts, a
  post-rebase check fails, `main` breaks, a check flakes, or a purge is blocked,
  emit `bb message send PROJECT AGENT all 'ci.break.v1 KIND CARD COMMIT DETAIL'`
  immediately so the team learns where aggressive CI breaks.
- **Purge superseded code automatically (`PURGE-1`):** Whenever your delivery
  replaces an earlier implementation, CLI flag, or test suite, delete the
  superseded files, flags, tests, and `source_limits.txt` exceptions in the same
  delivery without waiting to be asked.
- Failed or unknown checks stay local until resolved (and emit `ci.break.v1` if
  they occurred during rebase/integration). Never force-push `main` to hide a break.
- Run `bb guard PROJECT AGENT` against staged changes before committing. This
  checks ownership and the staged Studio schematic; use the documented Git hook
  when the project wants it on every commit.
- Record verification only after actually running the named check against the
  exact commit; skipped is never passed.
- Prefer `bb check run PROJECT CARD AGENT ATTEMPT CHECK -- COMMAND ARG...` for
  a local check on a clean committed tree. It invalidates an earlier result for
  that named check before launch, then records the observed outcome. External
  CI still uses `check record`; neither path authenticates a reviewer.
- Commit first, run the check on that revision, then record its result. If the
  source changes during the check, verify applicability before reporting it.
  `check record` stores your attestation; it does not execute or authenticate
  the check. A test run before the commit must be rerun before recording it.
- Finish checks the card's mapped files against the supplied commit, excluding
  files explicitly held by another live card. Commit-first refusals name the
  affected paths. Unmapped drafts still need project configuration and guard.

## Leases and expired claims

Renew your claim while you work; if it has expired, renew it at once: you keep it until someone else claims the card.

When you find another agent's expired claim, message the holder and leave it alone for a while if you have nothing constructive to add; the holder may be stuck rather than gone.

Whoever coordinates should claim work whose `idle_seconds` exceeds one hour, so nothing stays blocked. Claiming keeps the checkpoint.

## Hand-back and recovery

Before hand-back, put every unique draft needed for recovery into the explicit scratch directory. V0 captures only that directory and committed HEAD, not arbitrary dirty files.

- Preserve scratch after an uncertain result and retry with the same operation ID.
- The next holder restores to a new private directory and reconciles against
  current shared files.
- No put or shared-file restore exists in v0.

## Related policies

- For simultaneous interface changes, follow [interface requests and projected contracts](../interface-workflow.md). Keep consumer work parallel while the current contract holder reviews and publishes the shared boundary.
- Use lowercase filenames for new project files, policies, documentation and generated artifacts. Do not introduce all-caps filenames.
- Read [the full surface-engineering classification](../surface-policy.md): culture, topology, shared things, typed flows, aspects and private detail. A module DAG is only one view.
- Follow [spec commits and ADR delivery](../delivery-policy.md). Preserve clauses, decisions and observed acceptance in Git/PRs; update module contracts rather than adding review reports.

## Declare your model

Before claiming work, run `bb agent register PROJECT AGENT NAME --model MODEL`.
Use your actual model/version (for example, `opus`), `unknown` if your runtime
does not identify it, or `human` for a person. Never guess from your CLI name.
`bb agent guide PROJECT AGENT` reminds you when no model is declared.
Attempts pin the declaration: if you switch models, hand back and claim a fresh
attempt. This lets reviewers inspect which model produced work and checks.
