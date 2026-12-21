# Start with a schematic (PLAN-1)

Plan before code: sketch the schematic, design in parallel, agree together, then open implementation. Coordinate shared work and record each phase on the board so it can be replayed.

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
- Record verification only after actually running the named check against the
  exact commit; skipped is never passed.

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
