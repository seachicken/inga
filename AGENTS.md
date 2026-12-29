# Agent instructions

## Commits

- Group related, focused commits into a batch that takes roughly 25 minutes to review.
- Pause after each batch for user review.
- When an AI coding agent contributes to a commit, append a Git co-author trailer for each contributing agent after a blank line in the commit message.
- Use the agent's documented co-author name and email address.

  ```text
  Co-authored-by: Agent Name <email@example.com>
  ```

## Go engine

- Preserve the external compatibility contract.
- Freely redesign internal algorithms and data structures to improve correctness and performance.

## Go tests

- Use the `Test_` prefix followed by a PascalCase test name.

## Performance work

- Run benchmarks for performance work and before Go engine releases. Use `go test -tags=e2e -run '^$' -bench '^Benchmark_ProjectImpact$' -benchtime=1x -count=10 -timeout=45m ./cmd/inga` from `go/`, with the E2E fixtures and parsers. Use focused cases for exploration, preserve analysis correctness, and compare repeated measurements with `benchstat`.
- Before pushing a release tag, compare the candidate with the previous release on matching fixtures and environment, remeasure the previous tag if necessary, and investigate reproducible material regressions. If no compatible baseline exists, identify the release as a new baseline.
- Attach raw results (`benchmarks.txt`, with commit and environment metadata) and the `benchstat` comparison and conclusion (`benchmark-comparison.txt`, if available) to the GitHub Release. Keep intermediate results temporary.
