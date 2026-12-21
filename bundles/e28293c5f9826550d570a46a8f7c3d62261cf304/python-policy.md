# Python policy

Apply the [shared interface rules and size caps](language-policy.md). This file owns Python model, typing, documentation, tooling and delivery requirements. Configure project-specific choices here.

Rationale: [Python theory](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/python.md). PY-1 derives from TPY-2, PY-2 from TPY-5, PY-3 from TPY-1 and TPY-3, PY-4 from TPY-6, PY-5 from TPY-7 and PY-6 from TPY-8.

| Clause | Rule |
| --- | --- |
| PY-1 | Validated public models. |
| PY-2 | Behavioral docstrings. |
| PY-3 | Static and architectural conformance. |
| PY-4 | Serialization, compatibility and safe errors. |
| PY-5 | Effects, cancellation and resource ownership. |
| PY-6 | Reproducible packaging and evidence. |

## Interfaces and typing

- Put public protocols and data types in a small `interface.py` (or the project's documented equivalent). Use `typing.Protocol` for interchangeable providers, Pydantic models for public records and explicit typed errors. Import public interfaces across module boundaries; inject providers instead of importing their private implementation.
- Annotate all public parameters and returns, including test fakes at boundaries. Avoid `Any`, untyped dictionaries and unchecked casts crossing an interface. Validate untrusted input before constructing domain types. Document and isolate any necessary type suppression.
- Use the project's existing checker in strict mode: for example `mypy --strict src tests` or a project-local Pyright configuration with `typeCheckingMode: strict`. Choose one; do not add two checkers by default. Adapt paths to the repository and pin the tool in its normal development dependencies.
- Include a typed composition site that assigns the concrete provider to its `Protocol`; otherwise an unused protocol does not establish conformance. Check consumers and contract-compatible fakes as well as providers.
- Run behavioral contract tests for invariants, effects and failure cases. Static typing alone cannot prove them. Use the project's lint/import-boundary check where available; a directory named `_impl` is a convention, not access control.

## Validated public models (PY-1)

### Where models are used

- Use Pydantic `BaseModel` for public request, response and shared data records.
- Keep one authoritative definition in the owning interface and import it in consumers.
- Use named fields and explicit success/error models instead of generic payload dictionaries.
- Keep `Protocol` for operations and provider substitution; models describe data.
- Private implementation records may use dataclasses when they do not cross a boundary.

Declare Pydantic v2 in runtime dependencies and lock the resolved version with the
project environment. This is an opinionated default, not a bb protocol requirement.

### Validation at the boundary

Validate external input at entry and serialize through the model at exit. Declare
field constraints, defaults, unknown-field handling, coercion and mutation rules.

Default new boundary models to strict validation and rejection of extra fields;
document any compatibility-driven exception in the owning contract. Normalize
transport values explicitly before validation when required by that contract.

- Map validation failures to documented public errors without exposing sensitive input.
- Do not bypass validation for untrusted data.
- Retain strict static checking and behavioral tests covering valid data,
  rejected inputs and serialized responses.

### Default configuration

Default boundary configuration:

```python
ConfigDict(strict=True, extra="forbid", validate_default=True)
```

- Prefer `frozen=True` for shared value records; if mutation is part of the contract,
  use `validate_assignment=True` and test it.
- Frozen models do not make nested lists or dictionaries immutable: use immutable
  field types or explicitly owned copies.
- Define bounds and units, timezone/precision rules and finite-number requirements
  where applicable.
- Keep validators deterministic and free of network/database effects.

### Never skip validation

Do not use `model_construct()` or unchecked `model_copy(update=...)` with external
values. Revalidate replacements through the model; define instance-revalidation
behavior if existing model instances can arrive from outside the owner's trust
boundary.

Test the actual ingestion path: strict JSON validation and strict Python
object validation differ for some types. Do not silently coerce transport strings.
See [models](https://docs.pydantic.dev/latest/concepts/models/),
[configuration](https://docs.pydantic.dev/latest/api/config/) and
[strict mode](https://docs.pydantic.dev/latest/concepts/strict_mode/).

## Behavioral docstrings (PY-2)

### What to document

Write PEP 257 docstrings using Google-style sections for public modules, models,
protocols, methods and functions. Begin with a concise behavioral summary.

- Describe responsibility and ownership in the module docstring.
- Document model field meaning, constraints and invariants in class docstrings
  and field descriptions.
- Use `Args`, `Returns` and `Raises` where applicable.
- Explain accepted values, normalization, defaults, failure conditions, side
  effects, resource use and mutation where relevant.
- State when an operation has no external effects if that is a contract promise.
- Include a small example when it clarifies behavior.

Reference stable contract clauses alongside their explanation; clause IDs alone
are not documentation. Do not merely repeat names or type annotations.

Protocol docstrings carry provider obligations; implementations document
additional constraints without duplicating the whole contract.

### Checking docstrings

Enable Ruff's pydocstyle rules with the Google convention in normal project config
when implementing this policy. Review semantic accuracy and test documented behavior:
a docstring lint pass checks structure, not whether the promises are true.

Any narrow lint exception must state its scope and reason. Observe a
missing-docstring failure case before claiming this gate is verified.

## Static and architectural conformance (PY-3)

### Type checking models

Select one strict checker. With mypy, enable `pydantic.mypy` and its `init_typed`,
`init_forbid_extra` and `warn_required_dynamic_aliases` options. This checks model
construction more precisely; it does not replace runtime validation.

With another checker, prove equivalent required-field/wrong-type rejection for the
selected model patterns instead of assuming compatibility.

- Reject an incompatible provider at an explicit Protocol assignment.
- Avoid broad missing-import ignores and unparameterized generic types.

See the [Pydantic mypy integration](https://docs.pydantic.dev/latest/integrations/mypy/).

### Import boundaries

Use Import Linter for declared dependencies and private-provider boundaries, keeping
its config aligned with surfaces.json. TYPE_CHECKING imports or runtime Protocol
checks are not a substitute for the relevant static and behavioral checks.

## Serialization, compatibility and safe errors (PY-4)

### The serialized form is interface

Treat field names/aliases, required versus nullable fields, defaults, enum members,
unknown-field handling and serialized output as part of the interface.

- Coordinate breaking changes with consumers using interface-workflow.md.
- Derive schemas from the authoritative models; do not maintain independently
  handwritten copies.

### Serializing safely

Use explicit public response models and intentional serialization options. Test
JSON emitted through the real framework/adapter, including optional and unset
fields.

Do not enable duck-typed serialization globally: subclass-only fields can
include secrets.

### Safe errors

- Map internal exceptions to stable public errors; log only selected safe fields.
- Never return raw ValidationError details containing input or context.
- `hide_input_in_errors=True` helps printed errors but is not a complete redaction
  policy.
- Verify that malformed secret-bearing input cannot leak through responses,
  logs or recorded evidence.

See [serialization](https://docs.pydantic.dev/latest/concepts/serialization/).

## Effects, cancellation and resource ownership (PY-5)

### Effect ownership

Each external effect has an owner: inject clients, settings and clocks through
interfaces; avoid opening connections, reading mutable environment state or doing
network work on import.

- Load and validate configuration at the composition boundary.
- Use context managers or application lifespan for owned resources.
- Define whether borrowed dependencies may be closed and test cleanup on failure.

### Async code

For async code, document sync/async behavior, deadlines, cancellation and concurrency
limits.

- Do not block the event loop with synchronous IO.
- Prefer TaskGroup or the framework's structured task group over detached tasks;
  propagate cancellation after cleanup.
- Bound waits and retries; retry side effects only with an explicit idempotency
  contract.
- Exercise timeout/cancellation paths, not only successful responses.

See [Python task cancellation](https://docs.python.org/3.12/library/asyncio-task.html#task-cancellation).

## Reproducible packaging and evidence (PY-6)

### Dependencies

Declare the supported Python range, runtime dependencies and build backend in
pyproject.toml. Lock the application/development environment with the project's
existing tool and use its frozen/synchronized mode in CI.

Libraries express compatible dependency ranges rather than forcing their
development lock onto consumers.

Audit resolved dependencies with pip-audit or the existing equivalent before delivery;
record remediation or a scoped exception, not an automatic unreviewed upgrade.
A clean audit covers known advisories, not overall safety. See [pip-audit](https://github.com/pypa/pip-audit).

### Packaging

Prefer a src layout for new installable projects. Before delivery, build and install
the wheel in a clean environment and exercise its public imports/entrypoints without
checkout-path injection.

Distribute `py.typed` with typed library packages and verify consumer checking
against the installed artifact. See [pytest integration guidance](https://docs.pytest.org/en/stable/explanation/goodpractices.html)
and [distributing type information](https://typing.python.org/en/latest/spec/distributing.html).

### Behavioral tests

Behavioral tests cover the same contract for fakes and real providers, valid and invalid
boundary data, output compatibility and relevant effect failures.

- Use parameterized cases.
- Add property-based tests when a meaningful invariant spans many inputs.
- Do not add a second test framework or a blanket coverage target without a
  concrete gap.

Apply these rules to every Python surface you change. Verify the affected code and
configuration; selecting a policy does not establish conformance.

## Starting tool configuration

Merge these settings into the project's existing pyproject.toml; adapt paths and
selected rules. This snippet configures tools already installed in the locked
development environment; bb neither installs them nor chooses Python for a shell project.

```toml
[tool.ruff.lint]
extend-select = ["I", "B", "UP", "D", "C901"]

[tool.ruff.lint.pydocstyle]
convention = "google"

[tool.ruff.lint.mccabe]
max-complexity = 10

[tool.mypy]
strict = true
plugins = ["pydantic.mypy"]
files = ["src", "tests"]

[tool.pydantic-mypy]
init_typed = true
init_forbid_extra = true
warn_required_dynamic_aliases = true
```

### Running the tools

Run Ruff format --check, Ruff check, the chosen type checker, Import Linter and
pytest through the project's environment.

Ruff's `D` rules must be enabled explicitly; setting only the Google convention
does not enable them. Scope documented docstring exceptions for private/test code
if needed; do not disable public-contract checks.
See [Ruff docstring configuration](https://docs.astral.sh/ruff/faq/#does-ruff-support-numpy-or-google-style-docstrings).

### Proving the gates

Observe rejection of a missing public docstring, invalid/extra model fields, an
incompatible provider, a forbidden import and excess complexity before claiming
those gates.

Also test invalid defaults, relevant serialization/mutation behavior and
secret-safe error mapping. Keep results in spec commits/PR acceptance and bb
evidence, not a parallel review document.

### Tool summary

Prefer Ruff for formatting, lint and C901 complexity (default threshold 10), one strict type checker, Import Linter for dependency boundaries, and pytest for behavioral contracts. Configure them in normal project files. Static import analysis does not cover every ref, file, environment or runtime crossing.
