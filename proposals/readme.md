# Exploratory proposals

Keep ideas here when we have not decided whether to pursue them. A proposal is
not an implementation commitment or part of the agreed architecture.

Use one short, descriptively named Markdown file per idea. Include:

- **Status:** exploratory, accepted or declined.
- **Problem and benefit:** who would use it and why it might matter.
- **Possible approach:** the smallest useful version and alternatives.
- **Costs and open questions:** what could make it unsuitable or more complex.
- **Revisit when:** evidence or conditions that would justify evaluation.

Create a BotBoard card when we choose to evaluate or implement an idea. Evaluation
can end in rejection or deferral. If accepted, link the decision and work card,
then update the owning contracts and architecture documents. Keep discussion in
the proposal or board messages; Git preserves revisions without a change log.

## Ideas

- [Write-once keys](write-once-keys.md): should an entity type allow further
  revisions, or reject every new write after the first committed record?
- [Typed vector similarity index](vector-similarity-index.md): should UF OCaml
  types declare embedded text fields (`[@embed]`) so agents can use distributed
  likeness search to find seed nodes for iterated `/v1/graph` traversal?
