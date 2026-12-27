#!/bin/sh
set -eu
go version
node --version
npm --version
tsc --version
inga --help

workspace=$(mktemp -d)
trap 'rm -rf "$workspace"' EXIT
printf '%s\n' 'export function example(): number { return 1; }' > "$workspace/example.ts"
printf '%s\n' "$workspace/example.ts" | tsparser > "$workspace/ast.json"
node -e 'const ast = JSON.parse(require("node:fs").readFileSync(process.argv[1], "utf8")); if (!ast.statements?.length) throw new Error("TypeScript parser returned an empty AST");' "$workspace/ast.json"
