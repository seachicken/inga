//go:build e2e

package main

import (
	"bytes"
	"crypto/sha256"
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"strings"
	"testing"

	"github.com/seachicken/inga/go/internal/config"
	"github.com/seachicken/inga/go/internal/source"
)

// Benchmark_ProjectImpact measures the complete analysis pipeline with a fresh
// workspace for every run. Each scenario uses the same real source files and a
// deterministic subset of changed files, with one range covering each file.
func Benchmark_ProjectImpact(b *testing.B) {
	repository, err := filepath.Abs("../../..")
	if err != nil {
		b.Fatal(err)
	}
	home := repository
	if override := os.Getenv("INGA_TEST_PARSER_HOME"); override != "" {
		home = override
	}
	fixtures := filepath.Join(repository, "test", "fixtures")
	if override := os.Getenv("INGA_TEST_FIXTURES"); override != "" {
		fixtures = override
	}

	goProject := filepath.Join(repository, "go")
	if override := os.Getenv("INGA_TEST_GO_PROJECT"); override != "" {
		goProject = override
	}

	projects := []struct {
		name, path       string
		root             string
		include, exclude []string
	}{
		{name: "React", path: "react-typescript-todo", include: []string{"src/**"}, exclude: []string{"**/*.test.*"}},
		{name: "NestJS", path: "nestjs-realworld-example-app-prisma", include: []string{"src/**"}, exclude: []string{"**/*.test.*", "**/*.spec.*"}},
		{name: "GoInga", root: goProject, include: []string{"cmd/**", "internal/**"}, exclude: []string{"**/*_test.go"}},
		{name: "Kotlin", path: "general", include: []string{"src/main/kotlin/**"}},
		{name: "SpringBoot", path: "spring-boot-realworld-example-app", include: []string{"src/main/java/**"}},
		{name: "SpringTutorials", path: "spring-tutorials/spring-boot-modules", include: []string{
			"spring-boot-annotations-2/src/main/java/**", "spring-boot-runtime/src/main/java/**",
			"spring-boot-graphql/src/main/java/**", "spring-boot-data-2/src/main/java/**",
		}},
	}
	for _, project := range projects {
		b.Run(project.name, func(b *testing.B) {
			root := project.root
			if root == "" {
				root = filepath.Join(fixtures, filepath.FromSlash(project.path))
			}
			files, err := source.Discover(root, project.include, project.exclude)
			if err != nil || len(files) == 0 {
				b.Fatalf("discover %s (initialize fixture submodules): %v, %d source files", root, err, len(files))
			}
			// Hash ordering avoids grouping all small samples into one directory
			// while keeping the subsets stable and nested as the count increases.
			sort.Slice(files, func(i, j int) bool {
				left, right := sha256.Sum256([]byte(files[i].Path)), sha256.Sum256([]byte(files[j].Path))
				return bytes.Compare(left[:], right[:]) < 0
			})
			counts := []int{1, 10, 50, 100, len(files)}
			previous := 0
			for _, count := range counts {
				if count <= previous || count > len(files) {
					continue
				}
				previous = count
				b.Run(fmt.Sprintf("changed-files=%d", count), func(b *testing.B) {
					patch, lines := benchmarkChangedFiles(b, root, files[:count])
					b.ReportAllocs()
					var symbols, entries int
					b.ResetTimer()
					for i := 0; i < b.N; i++ {
						affected, results, err := analyze(root, home, strings.NewReader(patch), project.include, project.exclude, config.Config{})
						if err != nil {
							b.Fatal(err)
						}
						symbols = len(affected)
						entries = 0
						for _, group := range results {
							entries += len(group)
						}
					}
					b.StopTimer()
					if symbols == 0 || entries == 0 {
						b.Fatal("analysis returned no affected symbols or report entries")
					}
					b.ReportMetric(float64(len(files)), "source-files")
					b.ReportMetric(float64(count), "changed-files")
					b.ReportMetric(float64(lines), "changed-lines")
					b.ReportMetric(float64(symbols), "affected-symbols")
					b.ReportMetric(float64(entries), "report-entries")
				})
			}
		})
	}
}

func benchmarkChangedFiles(b testing.TB, root string, files []source.File) (string, int) {
	b.Helper()
	var patch strings.Builder
	var lines int
	for _, file := range files {
		data, err := os.ReadFile(filepath.Join(root, file.Path))
		if err != nil {
			b.Fatal(err)
		}
		contents := strings.TrimSuffix(string(data), "\n")
		count := strings.Count(contents, "\n") + 1
		lines += count
		fmt.Fprintf(&patch, "diff --git a/%s b/%s\n--- a/%s\n+++ b/%s\n@@ -0,0 +1,%d @@\n", file.Path, file.Path, file.Path, file.Path, count)
		for _, line := range strings.Split(contents, "\n") {
			fmt.Fprintf(&patch, "+%s\n", line)
		}
	}
	return patch.String(), lines
}
