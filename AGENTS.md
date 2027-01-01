# Agent instructions

## Commits

- When an AI coding agent contributes to a commit, append a Git co-author trailer for each contributing agent after a blank line in the commit message.
- Use the agent's documented co-author name and email address.

  ```text
  Co-authored-by: Agent Name <email@example.com>
  ```

## Go tests

- Use the `Test_` prefix followed by a PascalCase test name.
