//go:build e2e

package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	"github.com/seachicken/inga/go/internal/config"
	"github.com/seachicken/inga/go/internal/source"
)

func sessionParserHome() string {
	home := os.Getenv("INGA_TEST_PARSER_HOME")
	if home == "" {
		home = filepath.Join("..", "..", "..")
	}
	return home
}

func Benchmark_ContinuousImpact(b *testing.B) {
	home := sessionParserHome()
	fixtures := os.Getenv("INGA_TEST_FIXTURES")
	if fixtures == "" {
		fixtures = filepath.Join(home, "test", "fixtures")
	}
	for _, project := range []struct{ name, dir, pattern string }{
		{"SpringBoot", "spring-boot-realworld-example-app", "src/main/java/**"},
		{"Kotlin", "general", "src/main/kotlin/**"},
	} {
		b.Run(project.name, func(b *testing.B) {
			include := []string{project.pattern}
			original := filepath.Join(fixtures, project.dir)
			files, err := source.Discover(original, include, nil)
			if err != nil || len(files) == 0 {
				b.Fatalf("discover %s: %v (%d files)", original, err, len(files))
			}
			root := b.TempDir()
			for _, file := range files {
				path := filepath.Join(root, file.Path)
				if err := os.MkdirAll(filepath.Dir(path), 0755); err != nil {
					b.Fatal(err)
				}
				data, err := os.ReadFile(filepath.Join(original, file.Path))
				if err != nil {
					b.Fatal(err)
				}
				if err := os.WriteFile(path, data, 0600); err != nil {
					b.Fatal(err)
				}
			}
			path := filepath.Join(root, files[0].Path)
			data, err := os.ReadFile(path)
			if err != nil {
				b.Fatal(err)
			}
			patch, _ := benchmarkChangedFiles(b, root, files[:1])
			for _, mode := range []string{"Fresh", "Reused"} {
				b.Run(mode, func(b *testing.B) {
					session := newAnalysisSession(root, home)
					defer session.close()
					analyzeEdit := func(session *analysisSession) {
						_, results, err := session.analyze(strings.NewReader(patch), include, nil, config.Config{}, nil)
						if err != nil || len(results) == 0 {
							b.Fatalf("analysis: %v (%d groups)", err, len(results))
						}
					}
					if err := os.WriteFile(path, data, 0600); err != nil {
						b.Fatal(err)
					}
					analyzeEdit(session)
					b.ResetTimer()
					for i := 0; i < b.N; i++ {
						b.StopTimer()
						content := data
						if i%2 == 0 {
							content = append([]byte{' '}, data...)
						}
						if err := os.WriteFile(path, content, 0600); err != nil {
							b.Fatal(err)
						}
						b.StartTimer()
						if mode == "Fresh" {
							fresh := newAnalysisSession(root, home)
							analyzeEdit(fresh)
							fresh.close()
						} else {
							analyzeEdit(session)
						}
					}
					b.StopTimer()
				})
			}
		})
	}
}

func Test_E2EJVMSessionMatchesFreshAnalysis(t *testing.T) {
	root := t.TempDir()
	home := sessionParserHome()
	session := newAnalysisSession(root, home)
	defer session.close()
	write := func(path, content string) {
		t.Helper()
		if err := os.WriteFile(filepath.Join(root, path), []byte(content+"\n"), 0600); err != nil {
			t.Fatal(err)
		}
	}
	write("go.mod", "module example.org/session\n\ngo 1.24")
	write("sample.go", "package sample\nfunc Run() {}")
	write("A.java", "class A { static void run() {} }")
	write("B.java", "class B { void call() { A.run(); } }")
	write("Sample.kt", "fun first() = 1")
	var settings config.Config
	check := func(paths ...string) {
		t.Helper()
		var files []source.File
		for _, path := range paths {
			files = append(files, source.File{Path: path})
		}
		patch, _ := benchmarkChangedFiles(t, root, files)
		got, entries, err := session.analyze(strings.NewReader(patch), nil, nil, settings, nil)
		if err != nil {
			t.Fatal(err)
		}
		want, expected, err := analyze(root, home, strings.NewReader(patch), nil, nil, settings)
		if err != nil {
			t.Fatal(err)
		}
		if len(want) == 0 || !reflect.DeepEqual(got, want) || !reflect.DeepEqual(entries, expected) {
			t.Fatalf("%v: reused %v, fresh %v", paths, got, want)
		}
	}
	if _, err := exec.LookPath("tsserver"); err == nil {
		write("sample.ts", "export function run() { return 1 }")
		check("A.java", "sample.go", "sample.ts", "Sample.kt")
		if err := os.Remove(filepath.Join(root, "sample.ts")); err != nil {
			t.Fatal(err)
		}
	} else {
		check("A.java", "sample.go", "Sample.kt")
	}
	kotlin := session.parsers[source.Kotlin]
	write("Sample.kt", "fun second() = 2")
	check("Sample.kt")
	if kotlin == nil || session.parsers[source.Kotlin] != kotlin {
		t.Fatal("Kotlin parser was not reused across edits")
	}
	write("B.java", "class B { void renamed() { A.run(); } }")
	check("A.java")
	if err := os.Remove(filepath.Join(root, "B.java")); err != nil {
		t.Fatal(err)
	}
	settings.Servers = []config.Server{{Path: "."}}
	check("A.java")
	session.parsers[source.Java].Close()
	write("A.java", "class A { static void updated() {} }")
	check("A.java")
}
