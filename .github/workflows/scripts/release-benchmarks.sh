#!/usr/bin/env bash
set -euo pipefail

root=$(pwd)
output=${1:?benchmark output directory required}
mkdir -p "$output"
output=$(cd "$output" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export INGA_TEST_PARSER_HOME="$root"
export INGA_TEST_FIXTURES="$root/test/fixtures"
# Both engines analyze the candidate source tree, including its Go module.
export INGA_TEST_GO_PROJECT="$root/go"

samples=10
benchstat=$(go env GOPATH)/bin/benchstat
current="$output/benchmarks.txt"
baseline="$output/benchmark-baseline.txt"
comparison="$output/benchmark-comparison.txt"

# The fingerprint prevents comparisons across incompatible tools or workloads.
{
  printf 'testbed: %s\n' "$(uname -smr); $(lscpu | awk -F: '/^Model name:/{gsub(/^ +/, "", $2); print $2}'); $(nproc) CPUs"
  printf 'go-version: %s\n' "$(go version)"
  printf 'node-version: %s\n' "$(node --version)"
  printf 'typescript-version: %s\n' "$(tsc --version)"
  printf 'tsparser-version: %s\n' "$(npm list -g @seachicken/tsparser --depth=0 --json | jq -r '.dependencies["@seachicken/tsparser"].version')"
  printf 'java-version: %s\n' "$(java -version 2>&1 | awk '/version / && !found {print; found=1}')"
  printf 'javaparser-sha256: %s\n' "$(sha256sum libs/javaparser-21.jar | cut -d' ' -f1)"
  printf 'ktparser-sha256: %s\n' "$(sha256sum libs/ktparser.jar | cut -d' ' -f1)"
  printf 'benchmark-sha256: %s\n' "$(git grep -l -E '^func Benchmark' -- go/cmd/inga/'*_test.go' | sort | xargs sha256sum | sha256sum | cut -d' ' -f1)"
  printf 'samples: %s\n' "$samples"
  printf 'go-fixture-tree: %s\n' "$(git rev-parse HEAD:go)"
  printf 'kotlin-fixture-tree: %s\n' "$(git rev-parse HEAD:test/fixtures/general/src/main/kotlin)"
  for fixture in react-typescript-todo nestjs-realworld-example-app-prisma spring-boot-realworld-example-app spring-tutorials; do
    printf '%s-fixture: %s\n' "$fixture" "$(git -C "test/fixtures/$fixture" rev-parse HEAD)"
  done
} > "$work/environment.txt"
environment_id=$(sha256sum "$work/environment.txt" | cut -d' ' -f1)

measure() {
  local source_dir=$1 tag=$2 commit=$3 destination=$4
  {
    printf 'release: %s\nengine-commit: %s\nenvironment-id: %s\n' "$tag" "$commit" "$environment_id"
    cat "$work/environment.txt"
    printf 'command: go test -tags=e2e -run ^$ -bench . -benchtime=1x -count=%s -timeout=45m ./cmd/inga\n' "$samples"
  } > "$destination"
  (
    cd "$source_dir/go"
    go test -tags=e2e -run '^$' -bench '.' -benchtime=1x -count="$samples" -timeout=45m ./cmd/inga
  ) | tee -a "$destination"
}

previous_tag=$(gh release list --repo "$GITHUB_REPOSITORY" --exclude-drafts --exclude-pre-releases --limit 100 --json tagName --jq '.[].tagName' | awk -v current="$GITHUB_REF_NAME" '$0 != current && !found {print; found=1}')
measure "$root" "$GITHUB_REF_NAME" "$(git rev-parse HEAD)" "$current"

# Use the archived engine with the current harness for benchmark files it already has.
measure_previous() {
  local previous_commit harness
  previous_commit=$(git rev-parse "$previous_tag^{commit}") || return 1
  mkdir -p "$work/previous" || return 1
  git archive "$previous_commit" go | tar -x -C "$work/previous" || return 1
  while IFS= read -r harness; do
    if [[ -f "$work/previous/$harness" ]]; then
      cp "$harness" "$work/previous/$harness" || return 1
    fi
  done < <(git grep -l -E '^func Benchmark' -- go/cmd/inga/'*_test.go')
  measure "$work/previous" "$previous_tag" "$previous_commit" "$work/previous.txt" || return 1
  mv "$work/previous.txt" "$baseline"
}

# Show absolute release timings even when no comparable baseline is available.
write_summary() {
  local conclusion=$1
  {
    printf '## Benchmark results: %s\n\n' "$GITHUB_REF_NAME"
    printf '%s\n\n' "$conclusion"
    python3 - "$current" "$baseline" "$work/elapsed.csv" <<'PY'
import csv
import sys
from collections import defaultdict
from pathlib import Path
from statistics import median


def timings(path):
    samples = defaultdict(list)
    if not Path(path).is_file():
        return samples
    for line in Path(path).read_text().splitlines():
        if line.startswith("Benchmark") and len(line.split()) > 2 and "ns/op" in line.split():
            fields = line.split()
            samples[fields[0].removeprefix("Benchmark")].append(float(fields[2]) / 1e9)
    return samples


current, previous = timings(sys.argv[1]), timings(sys.argv[2])
comparisons = {}
if Path(sys.argv[3]).is_file():
    with open(sys.argv[3], newline="") as stream:
        comparisons = {row[0]: row for row in csv.reader(stream)
                       if len(row) == 7 and row[0] in current}
print(f"{len(current)} workloads, {sum(map(len, current.values()))} candidate measurements. Times are medians in seconds.\n")
print("| Workload | Samples | Previous (s) | Current (s) | Change | benchstat |")
print("| --- | ---: | ---: | ---: | ---: | --- |")
for name, values in current.items():
    label = name.removeprefix("_").rsplit("-", 1)[0]
    candidate = median(values)
    row = comparisons.get(name)
    if name in previous and row and row[1] and row[3] and row[5]:
        baseline = median(previous[name])
        delta = (candidate / baseline - 1) * 100
        print(f"| {label} | {len(values)} | {baseline:.6f} | {candidate:.6f} | {delta:+.1f}% | {row[5]} ({row[6]}) |")
    else:
        print(f"| {label} | {len(values)} | — | {candidate:.6f} | — | — |")

pairs = [(name, name.replace("/Fresh-", "/Reused-"))
         for name in current if "/Fresh-" in name]
pairs = [(fresh, reused) for fresh, reused in pairs if reused in current]
if pairs:
    print("\n### Session reuse speedup\n")
    print("| Workload | Fresh (s) | Reused (s) | Speedup |")
    print("| --- | ---: | ---: | ---: |")
    for fresh, reused in pairs:
        a, b = median(current[fresh]), median(current[reused])
        label = fresh.removeprefix("_").rsplit("/Fresh-", 1)[0]
        print(f"| {label} | {a:.6f} | {b:.6f} | {a / b:.1f}x |")
PY
  } >> "$GITHUB_STEP_SUMMARY"
}

if [[ -z "$previous_tag" ]]; then
  printf 'New baseline for %s: no previous published stable engine release.\n' "$GITHUB_REF_NAME" > "$comparison"
  write_summary "$(cat "$comparison")"
  exit 0
fi

reused_baseline=false
if gh release download "$previous_tag" --repo "$GITHUB_REPOSITORY" --pattern benchmarks.txt --output "$work/downloaded.txt" &&
   grep -Fxq "environment-id: $environment_id" "$work/downloaded.txt"; then
  cp "$work/downloaded.txt" "$baseline"
  reused_baseline=true
else
  echo "No compatible benchmark asset for $previous_tag; measuring it on this runner."
  if ! measure_previous; then
    printf 'New baseline for %s: could not measure previous release %s with the current harness.\n' "$GITHUB_REF_NAME" "$previous_tag" > "$comparison"
    write_summary "$(cat "$comparison")"
    exit 0
  fi
fi

compare() {
  local ignore=release,engine-commit,command
  "$benchstat" -ignore "$ignore" "$baseline" "$current" > "$comparison" || return 2
  "$benchstat" -ignore "$ignore" -filter '.unit:sec/op' -format csv "$baseline" "$current" > "$work/elapsed.csv" || return 2
  python3 - "$work/elapsed.csv" "$baseline" "$current" "$samples" >> "$comparison" <<'PY'
from collections import Counter
import csv
import sys

# Hosted runner timings are noisy. Only flag statistically detected regressions
# of at least 20% in an individual end-to-end elapsed-time workload.
with open(sys.argv[1], newline="") as stream:
    rows = {row[0]: row for row in csv.reader(stream) if len(row) == 7}
def samples_in(path):
    with open(path) as stream:
        return Counter(line.split()[0].removeprefix("Benchmark") for line in stream
                       if line.startswith("Benchmark") and len(line.split()) > 2 and "ns/op" in line.split())

before, after = samples_in(sys.argv[2]), samples_in(sys.argv[3])
expected_samples = int(sys.argv[4])
shared = before.keys() & after.keys()
if not after or any(count != expected_samples for count in after.values()):
    print("\nIncomplete current elapsed-time results; review the benchmark metadata.")
    sys.exit(2)
if not shared:
    print("\nNo comparable elapsed-time workloads; current results establish a baseline.")
    sys.exit(2)
if any(before[name] != expected_samples or name not in rows
       or not all(rows[name][i] for i in (1, 3, 5)) for name in shared):
    print("\nIncomplete shared elapsed-time results; review the benchmark metadata.")
    sys.exit(2)
new = after.keys() - before.keys()
if new:
    print("\nNew benchmark workloads (baseline only):")
    for name in sorted(new):
        print(name)
rows = [rows[name] for name in sorted(shared)]
regressions = [row for row in rows if row[5].endswith("%") and float(row[5][:-1]) >= 20]
if regressions:
    print("\nPotential material elapsed-time regressions (>=20% and statistically significant):")
    for row in regressions:
        print(f"{row[0]}: {row[5]} ({row[6]})")
    sys.exit(1)
print("\nNo statistically significant elapsed-time regression of 20% or more was detected.")
PY
}

status=0
compare || status=$?
if [[ $status != 0 && $reused_baseline == true ]]; then
  echo "Rechecking potential regression against $previous_tag on the current runner."
  if measure_previous; then
    status=0
    compare || status=$?
  fi
fi
printf '\nCompared %s against %s.\n' "$GITHUB_REF_NAME" "$previous_tag" >> "$comparison"
if [[ $status == 1 ]]; then
  conclusion="Potential material regression against $previous_tag (at least 20%, statistically significant). Review the comparison artifact."
  echo "::warning::$conclusion"
  write_summary "$conclusion"
  exit 0
fi
if [[ $status == 0 ]]; then
  write_summary "No statistically significant elapsed-time regression of 20% or more detected against $previous_tag."
else
  conclusion="Could not compare timing results against $previous_tag; current results are recorded as a baseline."
  echo "::warning::$conclusion"
  printf '\n%s\n' "$conclusion" >> "$comparison"
  : > "$work/elapsed.csv"
  write_summary "$conclusion"
fi
