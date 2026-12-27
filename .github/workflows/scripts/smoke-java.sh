#!/bin/sh
set -eu
go version
java -version
gradle --version
mvn --version
workspace=$(mktemp -d)
trap 'rm -rf "$workspace"' EXIT
mkdir -p "$workspace/src/main/java"
cat > "$workspace/src/main/java/Example.java" <<'JAVA'
package smoke;
public class Example {
    public void run() {}
}
JAVA
printf '%s\n' \
  'diff --git a/src/main/java/Example.java b/src/main/java/Example.java' \
  '--- a/src/main/java/Example.java' \
  '+++ b/src/main/java/Example.java' \
  '@@ -3 +3 @@' \
  '-    public void run() { /* old */ }' \
  '+    public void run() {}' \
  | inga --root-path "$workspace" --output-path "$workspace/.inga" --diff -
grep -F '"name":"run"' "$workspace/.inga/report.json"
