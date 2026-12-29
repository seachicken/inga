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

- Run focused project benchmarks for performance work (`go/cmd/inga/benchmark_test.go`), preserve analysis correctness, and use `benchstat` for repeated comparisons.
- Release CI runs the full benchmark suite, compares the candidate with the previous published engine release, and attaches raw measurements and the comparison to GitHub Releases. Check the benchmark job and investigate material regressions before completing a release.
