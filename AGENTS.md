Start with a schematic. Agree the design on bb before writing code or tests.

## Documentation contract

Read [engineering culture](docs/culture.md). The README and design documents
describe the destination, using normative design language. Keep one brief WIP
notice in the README. Never use README/docs as implementation inventories,
change logs or accounts of differences between previous and present states.
Board cards hold gaps and acceptance; commits hold decisions and verification.

## First steps

1. Read .botboard/bundle/skills/work.md first.
2. Run `bb board status`, then `bb agent guide PROJECT AGENT` using your
   registered IDs.
3. When available for work, run `bb coordinator join PROJECT AGENT`.
   An active coordinator gets one request per agent and lease. If vacant,
   offer to coordinate. Only register a provider or hand off a session
   when the user authorizes sharing project context with that provider.
4. Follow the pinned policy for your attempt.

## Starter workflow

1. **Map.** Map the journey, owners, dependencies and failure paths.
   - Before claiming work, map planned files in .botboard/project.json and
     apply changes with `bb project configure`.
   - Register participants and claim separate cards, contracts and files.
   - Use one shared tree. Preserve other workers' edits.
2. **Design in parallel.** Define culture, interfaces, aspects, shared
   utilities and static HTML mockups for UI work.
   - Record each owner's and consumer's agreement to the same design commit.
   - The coordinator records opening only after all agree.
   - Follow the plan.v1 sequence in the work skill.
3. **Coordinate through bb.** Agents send their own requests, decisions and
   results. Follow .botboard/bundle/interface-workflow.md.
   - The contract holder reviews proposed changes and publishes a pinned
     projection.
   - Consumers can build against it while helpers take separate cards and
     file claims.
   - Keep the original consumer card active and the contract with its holder.
4. **Review delegated results on the board.**
   - Verify the real provider with its consumers, record actual checks
     against exact commits, confirm and finish.
   - Reopen design review if shared terms change.
   - On restart read the full `bb message list PROJECT` for unresolved
     requests and replies.

## Audit a trusted local board

Run this from the source root:

```sh
bb board audit PROJECT
```

- Append reviewer IDs to check the roster.
- Replay checks recorded planning order and attempts.
- Review delegation and test results separately.
- Pass `--json` to inspect the full event log; output includes messages, so keep it private.
