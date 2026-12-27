# <img src=".github/logo.png" align="right" width="100"> Inga

[![CI](https://github.com/seachicken/inga/actions/workflows/ci.yml/badge.svg)](https://github.com/seachicken/inga/actions/workflows/ci.yml)

A static analysis tool that searches references from changed code to detect entry points that have a strong impact on the user.

## Why?

Code changes daily, and it is always important to check the impact of changes.
In many cases, checking the impact of a change depends on how vigilant the author is in writing the code, making it difficult to detect unintended effects during the code review and QA phases.
This tool improves software quality by detecting unintended changes at an early phase.

## Supported Languages

- Java
- JavaScript
- Kotlin
- TypeScript

## Usage

```sh
inga [options]
```

### Options

`--diff <string>`

Analyze the result of `git diff --unified=0` (use "-" to read from standard input)

`--root-path <string>`

Relative path of the project to be analyzed, so if you do not give this option, it defaults to the command execute path.

`--include <string>`

Filenames of glob pattern matching to include from analysis. (e.g. "core/**/*.ts")

`--exclude <string>`

Filenames of glob pattern matching to exclude from analysis. (e.g. "**/*.test.(ts|tsx)")

### Spring Boot service connections

Inga can infer HTTP connections from Spring Boot application names, ports and context paths. If services share an address or use a deployment-specific hostname, add an optional `.inga.yml` file to the workspace root:

```yaml
servers:
  - path: services/orders
    clients:
      - path: services/api
```

Paths are relative to the workspace root. For a configured server, Inga searches its listed client modules and gives those connections priority when matching HTTP methods and paths. Unconfigured servers still use automatic discovery. If more than one explicitly connected service has a matching endpoint, the URL authority helps distinguish them.

### Run on IntelliJ

[Inga for IntelliJ](https://github.com/seachicken/intellij-inga)

### Run on GitHub Actions

[Inga Action](https://github.com/seachicken/inga-action)

#### Example projects

- [spring-boot-realworld-example-app](https://github.com/seachicken/spring-boot-realworld-example-app/blob/master/.github/workflows/inga.yml)
