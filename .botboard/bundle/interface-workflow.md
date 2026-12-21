# Interface requests and projected contracts

This is an editable working protocol for agents. It uses existing bb cards, contract/file claims, durable messages and checkpoints. The message kinds below are conventions in message text, not new client transitions. Read language-policy.md for language-specific interface and checking rules.

## The pattern

One current contract holder serializes decisions about a public boundary. Many consumers can request changes and implement against an agreed projected revision at the same time. The holder is a reviewer and integrator, not the sole implementation worker.

Separate three facts:

| Fact | Meaning |
| --- | --- |
| Request | Proposes a change. |
| Reviewed projection | An agreement to implement exact candidate bytes. |
| Publication | Names the actual source commit. |

Neither a request nor a projection grants write permission or establishes delivered compatibility.

### Message kinds

| Message | Sent by | Step |
| --- | --- | --- |
| `surface.request` | Requester | 3 |
| `surface.review` | Holder | 5 |
| `surface.adopt` | Consumer | 6 |
| `surface.publish` | Holder | 7 |

### 1. Hold separate claims

The provider's work card holds the module contract and the exact public files it may edit. Consumers hold their own cards and files.

Read the board to discover the current holder; do not assume a permanent owner name. In v0 these are claims with forgiving leases: an expired claim stays valid until another agent claims the card.

### 2. Write the proposal

A requester creates a proposal card whose acceptance is review and explicit disposition (not an assumption that its API will be implemented), scoped to the provider module, without acquiring the provider's contract or files.

- In private scratch, write the requested contract, rationale, acceptance and affected consumers.
- Identify the source base commit and current interface blob IDs with standard Git.
- Hand back this proposal card to capture that scratch in an immutable, reachable checkpoint.
- Keep the requester's consumer work card active.

### 3. Send the request

Send the holder a `surface.request` message with the proposal card and exact checkpoint ID. Preserve one checkpoint per proposal revision by policy; a revision uses a new card. The bb client does not freeze these cards.

After restoring, verify the restored bytes against the expected checkpoint’s draft tree with Git, and verify that the card still names that checkpoint. A card re-read alone cannot prove the restored bytes if a revision raced the restore; a different revision is not interchangeable.

### 4. Review every request

The holder reads all outstanding requests for that boundary, acknowledges receipt, reviews compatibility and resolves each request explicitly: accept, revise or reject.

- Acknowledgment does not mean approval.
- Compatible simultaneous requests may be combined.
- Conflicting requests require a stated choice, not last-writer-wins.

### 5. Publish a projection

For accepted work, the holder creates a separate projection card and captures exact proposed interface files, compatibility examples, test doubles where useful, migration notes and the accepted request IDs.

Hand back that projection card, not the provider work card: the provider's contract claim must remain held. Publish a `surface.review` decision identifying the exact projection checkpoint and the holder's current attempt.

One agreed projection per surface is current; a replacement names the revision it supersedes and the disposition of every pending request.

### 6. Consumers adopt the projection

Consumers restore that projection into fresh private scratch and send `surface.adopt` identifying its checkpoint. Develop against those exact bytes using a process-local test adapter or temporary composition.

- Do not replace shared interface files, alter repository-wide import settings or create a worktree.
- Projected contracts and doubles must be distinguishable from the real provider.
- Keep unique drafts recoverable.

### 7. The holder publishes the real provider

The holder implements or delegates provider internals under separate in-scope file claims.

Before publication, re-read the contract claim and compare the current public-file blob IDs to the agreed base. Unrelated source commits need not invalidate the projection, but changed boundary bytes require review.

The holder publishes through ordinary Git, runs the required real-provider/consumer checks against the actual commit, records their actual outcomes and announces `surface.publish` with the commit and projection ID.

### 8. Consumers switch to the real boundary

Consumers replace the projection with the real published boundary and rerun type/contract/integration checks. Only then record normal exact-source-commit evidence and finish.

- A projection-only pass cannot be relabelled as a real-provider pass.
- Close proposal/projection work through an explicit disposition.
- Preserve checkpoints and scratch until dependent work is reconciled.

## Coordinated delegation (DELEGATE-1)

A coordinator may schedule agents and create cards. Put the actual request,
decision, adoption and result on the board so another coordinator can resume.

Agents send their own messages where possible. A relay sends as itself, naming
the contributor and linking the original request. A relay cannot approve for
a holder or silently infer consent.

### Ask the holder

Keep the consumer card active. Address the need to the current contract
holder.

- For a public change use the checkpoint workflow above.
- For help under an unchanged interface, pin its existing commit and interface blobs.

### Delegate to a helper

A holder can send `surface.delegate` to a helper. Use the JSON envelope
below with a stable `reply_to`, holder card and attempt, helper card, exact
files, acceptance, and projection checkpoint or published base.

- The helper claims a separate scoped card and just those files, verifies the
  live holder and pin, then replies `surface.accept` with its own attempt or
  `surface.block` with the unmet need.
- The holder retains the contract.
- No delegation by implication, including through imports.

### Work in parallel

After design agreement the consumer can build against the adopted interface
while the provider and helper work independently. Keep projection feedback
in messages.

On changed terms, stop affected work, preserve drafts, renew agreement and
explicitly reassign or cancel outstanding requests.

### Report, accept and confirm

1. The helper sends `surface.result` with the helper attempt, pin, delivered
   commit, check names, outcomes and any remaining risks.
2. The holder checks those bytes, records real verification and explicitly
   accepts or requests revision in a linked reply.
3. Consumers confirm against the integrated source with `surface.confirm`
   before closing.

Use actual board evidence for checks.

### At handoff

Replay full project messages by ID and reply links alongside current claims,
checkpoints and evidence. List unanswered requests, stale attempts, pending
reviews and unconfirmed consumers.

Recent messages alone can omit an outstanding obligation. These are cooperative rules.

## Portable review envelope

Use JSON as `bb message send` text so another agent can inspect it without a new service. These fields are working-protocol conventions; v0 stores the text without validating this schema.

```json
{
  "format": 1,
  "kind": "surface.request",
  "surface": "utility",
  "request": "request-pagination-r1",
  "requester_card": "consumer-search",
  "proposal_card": "request-pagination-r1",
  "checkpoint": "<full checkpoint tree ID>",
  "base_commit": "<full source commit ID>",
  "base_interfaces": {"src/utility/interface": "<full Git blob ID>"},
  "requires": ["bounded page results", "stable empty-result behavior"],
  "affected_consumers": ["search"],
  "reply_to": null
}
```

### Fields by message

| Message | Fields |
| --- | --- |
| Review | `request` (or all `requests` in a combined revision), `decision`, `holder_card`, `holder_attempt`, `projection_card`, `projection_checkpoint`, `base_interfaces`, `supersedes` and `reason`. Rejection/revision decisions need no projection. |
| Published announcement | Adds `source_commit` and recorded evidence IDs/check names. |
| Adoption and projection-only validation | Name the exact projection checkpoint and consumer card. |

- Replies reference durable message IDs, not chronological position.
- Use stable operation IDs when retrying uncertain sends; do not reuse an operation ID for changed contents.

## Review cadence and latency

### Cadence

Default project guidance: during an active interface negotiation, the holder and participating consumers read the board at most every 2 seconds while available, and between bounded work steps. Outside negotiation, read at task boundaries.

Change this cadence here for the project's scale and Git host limits. Do not interrupt an in-flight source edit to act on an unreviewed request.

### Reading the board

Use `bb --json board status` when ownership and messages must be interpreted together; `bb --json message list PROJECT` is a lighter command surface but still reads the complete board. A remote-backed read fetches Git.

- Deduplicate stable message IDs.
- Record a durable review or acknowledgment before treating a request as handled.
- On restart, re-read unresolved requests and decisions.
- Failed reads retain the last observation as stale; they are not an empty inbox.

### Latency

Observed response latency is send/push time + read/fetch interval + agent/tool processing. Two seconds is a cooperative polling target, not a realtime SLA.

There is currently no built-in watcher, inbox cursor, typed request queue or live HTML update. The board HTML is a snapshot. Do not write one board message per poll, keystroke or file edit.

## Races, changes and authority

- **Two requests:** keep both IDs and both proposed checkpoints. The holder combines or explicitly rejects/revises them and broadcasts one exact agreed projection. No consumer guesses which draft won.
- **Two reviewers:** only the currently recorded contract holder's decision is authoritative under this working policy. A message's actor name alone grants no authority. V0 accepts arbitrary message text; agents must validate the referenced attempt against board state. This is cooperative, not cryptographic enforcement.
- **Holder handoff:** capture the unresolved request IDs, current projection and decisions in the holder's scratch checkpoint. A successor takes a fresh claim and explicitly revalidates the projection before continuing. Late decisions from the previous attempt are stale. V0 claims expire, but nothing takes over automatically; a successor claims the expired card explicitly.
- **Superseded projection:** retain its exact checkpoint. Notify every adopter. Each consumer acknowledges migration, a block or cancellation. Do not silently switch a running consumer to different interface bytes.
- **Changed base:** compare the boundary files, not merely wall-clock age or unrelated HEAD movement. Re-review a stale base. If a current projection is revised, update the decision before dependents adopt it.
- **Several provider surfaces:** pin a projection vector (surface → checkpoint) on the consumer card and check that combination. One holder cannot approve another boundary. Agree publication order and avoid holding unrelated contracts while waiting for them; a cyclic agreement needs an explicit joint design decision, not hidden cross-surface atomicity.
- **Disconnection:** continue provisional local work against the pinned projection if useful. Obtain current authority before shared edits/publication. A missing message is not consent.
- **Publication uncertainty:** source Git publication and a board announcement are separate effects. Check the actual source ref and operation receipt before retrying; never force-push to resolve disagreement.
- **Completion:** request acceptance, projected compatibility, source publication and actual consumer compatibility are separate outcomes. A rejected request is resolved by an explicit decision; it is not a claim that the requested API was implemented. Proposal/checkpoint cards are preserved until their source-backed disposition can be completed under the project's finish policy.

## What the client enforces today

The client checks current card attempts, permitted resource scope, competing contract/file claims, retained checkpoint capture, stable operation identity and its existing finish policy.

It does not validate review envelopes, select the current projection, fence ordinary filesystem edits, execute a checker, require every declared check or reject a forged approval message. Those remain visible working-protocol obligations.

Do not claim that conventions supply stronger enforcement than the client actually implements.
