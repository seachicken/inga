# Agent instructions

## Commits

- Keep each commit small enough to review in roughly one 25-minute session.
- When an AI coding agent contributes to a commit, append a Git co-author trailer for each contributing agent after a blank line in the commit message.
- Use the agent's documented co-author name and email address.

  ```text
  Co-authored-by: Agent Name <email@example.com>
  ```

## Go engine

- Preserve the external compatibility contract.
- Freely redesign internal algorithms and data structures to improve correctness and performance.

## Go tests

- Use the `Test_` prefix for test functions.
- Separate descriptive parts of test names with underscores.
