# TypeScript policy

Apply the [shared interface rules](language-policy.md).
Rationale: [TypeScript theory](https://github.com/Percolation-Labs/BotBoard/blob/main/docs/theory/typescript.md), TTS-1 to TTS-6.

## Types and interfaces

- Enable strict checking in tsconfig.
- Publish small interfaces and types; validate external data before it enters a typed boundary.
- Avoid any and unchecked assertions in public interfaces.
- Check providers, consumers and contract-compatible fakes with the project's type checker and behavior tests; a bundle/build step is not automatically a type check.

## Tools and evidence

- Use the existing formatter, ESLint (including project-selected complexity rules), tsc and dependency checker.
- Keep tool choices and thresholds in normal configuration files.
- Prove rejection of incompatible types and forbidden dependencies.
- Separate structural typing from validation and behavioral evidence.
