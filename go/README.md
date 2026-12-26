# Go migration

The Go engine will provide low-latency impact analysis for editor integrations and CLI callers.

## Compatibility boundary

Keep the existing CLI arguments, JSON-RPC framing and methods used by IntelliJ, including initialize, shutdown, configuration, textDocument/didChange and inga/diffChanged. Preserve report.json (0.2), error.json (0.1), state.json and their position conventions. Capture representative legacy outputs as fixtures before implementing replacements.

Initially use adapters for the current Java, Kotlin and TypeScript parsers, TypeScript language client and JVM dependency helpers. Their packaging and startup costs will be measured before deciding whether to replace them.

## Engine

The legacy engine is a source of behavioral reference cases. Internal algorithms, data structures and module boundaries can be freely redesigned for correctness and performance.

Maintain a workspace snapshot with per-file declarations, resolved references, unresolved references and entry points. Build a reverse index from canonical symbol identities to referring symbols; retain file ownership of each contribution for removal and replacement. Symbol identities must distinguish overloads and language/module scope.

An analysis request maps changed ranges to symbols and traverses reverse edges to entry points, including existing cross-service relationships. Track visited symbols to handle cycles. Preserve deterministic output and use the legacy analyzer as a reference for semantic parity.

On change, parse the affected file, replace its contributions, and invalidate dependent resolution when declarations, imports, classpaths or configuration change. Publish an internally consistent snapshot after updates. On new requests, discard superseded work and prevent outdated results from replacing more recent reports. Handle additions, deletions and renames. Keep the CLI and server as adapters to this same engine.

## Performance

Measure cold indexing, warm startup, single-file update, impact traversal and end-to-end report latency separately. Record median and p95 results, peak RSS and packaged binary/dependency sizes. Use identical source trees and diffs for legacy and Go comparisons. Use existing Java/Kotlin/TypeScript fixtures and the Spring realworld project; include repeated edits, deletion, cycles, overloads and cross-service calls.

Initial optimization hypotheses to verify:
- analyzer/base.lisp find-references scans scoped files for each symbol.
- ast-index/disk.lisp get-ast reads and decodes serialized ASTs repeatedly.
- Index construction grows a linked list by repeated append.

Target: warm single-file edit to report p95 below 200 ms on a recorded representative local project. Treat this as an initial benchmark goal, not an established result; report slower cases separately.

## Review sequence

Each change should fit a roughly 25-minute review. Split further if needed.

1. Document compatibility and performance measurement (this document).
2. Capture baseline fixtures and benchmark measurements with the existing engine.
3. Create the Go module and implement diff range parsing with parity fixtures.
4. Implement file discovery and file lifecycle events.
5. Add a parser adapter and one language's declaration/reference extraction.
6. Implement symbol identity and file-owned reverse indexing.
7. Implement reverse traversal and entry-point output; compare legacy fixtures.
8. Add incremental updates and invalidation with edit benchmarks.
9. Add JSON-RPC/report adapters and exercise the IntelliJ integration.
10. Expand language and cross-service parity, then measure packaging and optimize parser dependencies.
