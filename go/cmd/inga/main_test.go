package main

import (
	"net/url"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
	"github.com/seachicken/inga/go/internal/config"
	"github.com/seachicken/inga/go/internal/index"
	"github.com/seachicken/inga/go/internal/report"
)

func Test_ServiceConnectionReport(t *testing.T) {
	root := t.TempDir()
	workspace := index.NewWorkspace(root)
	users := "users/src/main/java/Users.java"
	api := "api/src/main/java/Api.java"
	for _, path := range []string{users, api} {
		absolute := filepath.Join(root, path)
		if err := os.MkdirAll(filepath.Dir(absolute), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(absolute, []byte("changed\ncontroller\n"), 0600); err != nil {
			t.Fatal(err)
		}
	}
	workspace.ReplaceAnalysis(users, analyzer.Analysis{Symbols: []analyzer.Symbol{
		{ID: "service", Name: "service", Start: 0, End: 6, Position: 0},
		{ID: "endpoint", Name: "endpoint", Start: 8, End: 18, Position: 8, HTTPRoutes: []analyzer.HTTPRoute{{Method: "GET", Path: "/"}}},
	}, References: []analyzer.Reference{{Caller: "endpoint", Target: "service"}}})
	workspace.ReplaceAnalysis(api, analyzer.Analysis{Symbols: []analyzer.Symbol{
		{ID: "client", Name: "client", Start: 0, End: 6, Position: 0},
		{ID: "controller", Name: "controller", Start: 8, End: 18, Position: 8},
	}, References: []analyzer.Reference{{Caller: "controller", Target: "client"}}, HTTPCalls: []analyzer.HTTPCall{{Caller: "client", Host: "localhost", Port: "8080", Route: analyzer.HTTPRoute{Method: "GET", Path: "/"}}}})
	impacts, connections := workspace.ImpactTrace(users, 0, 6)
	ids := []string{"service", "endpoint", "client", "controller"}
	reporter := &impactReporter{root: root, contents: make(map[string]string)}
	entries, err := reporter.entries(workspace.Locations(ids), impacts, connections, report.Position{Path: users, Line: 1, Offset: 1})
	if err != nil {
		t.Fatal(err)
	}
	if len(entries) != 5 {
		t.Fatalf("unexpected entries: %+v", entries)
	}
	count := 0
	for _, entry := range entries {
		if entry.Type == "connection" {
			count++
			if entry.Service != "" || entry.Entrypoint.Name != "client" || entry.Origin.Name != "endpoint" {
				t.Errorf("invalid connection: %+v", entry)
			}
			continue
		}
		if entry.Service == "api" && (entry.Origin.Path != api || entry.Origin.Name != "client") {
			t.Errorf("remote origin leaked into api card: %+v", entry)
		}
		if entry.Service == "users" && (entry.Origin.Path != users || entry.Origin.Name != "service") {
			t.Errorf("incorrect users origin: %+v", entry)
		}
	}
	if count != 1 {
		t.Fatalf("got %d connections", count)
	}
}

// A single diff range can modify several declarations. Each reachable caller
// must be attributed to the declaration it actually depends on.
func Test_ChangedDeclarationOrigins(t *testing.T) {
	root := t.TempDir()
	const path = "sample.go"
	for name, contents := range map[string]string{
		"go.mod": "module example.com/sample\n\ngo 1.23\n",
		path: `package sample

type Record struct {
	Value int
}

func first() int { return 1 }
func second() int { return 2 }
func callerFirst() int { return first() }
func callerSecond() int { return second() }
`,
	} {
		if err := os.WriteFile(filepath.Join(root, name), []byte(contents), 0600); err != nil {
			t.Fatal(err)
		}
	}
	patch := `diff --git a/sample.go b/sample.go
--- a/sample.go
+++ b/sample.go
@@ -4 +4 @@
- Value string
+ Value int
@@ -7,2 +7,2 @@
-func first() int { return 0 }
-func second() int { return 0 }
+func first() int { return 1 }
+func second() int { return 2 }
`
	var targets []report.Position
	_, results, err := analyzeWithProgress(root, "", strings.NewReader(patch), nil, nil, config.Config{}, func(positions []report.Position) {
		targets = append(targets, positions...)
	})
	if err != nil {
		t.Fatal(err)
	}
	want := map[string]struct {
		name string
		line int
	}{
		"Value":        {"Value", 4},
		"first":        {"first", 7},
		"callerFirst":  {"first", 7},
		"second":       {"second", 8},
		"callerSecond": {"second", 8},
	}
	if len(targets) != 3 || targets[0].Name != "Value" || targets[1].Name != "first" || targets[2].Name != "second" {
		t.Fatalf("unexpected analysis targets: %+v", targets)
	}
	seen := make(map[string]bool)
	for _, group := range results {
		for _, entry := range group {
			if entry.Type != "entrypoint" {
				continue
			}
			expected, ok := want[entry.Entrypoint.Name]
			if !ok || entry.Origin.Name != expected.name || entry.Origin.Line != expected.line || entry.Origin.Path != path {
				t.Errorf("unexpected origin for %s: %+v", entry.Entrypoint.Name, entry.Origin)
			}
			seen[entry.Entrypoint.Name] = true
		}
	}
	for name := range want {
		if !seen[name] {
			t.Errorf("missing impact for %s", name)
		}
	}
}

func Test_CursorSelectsOnlyContainingChangedDeclaration(t *testing.T) {
	root := t.TempDir()
	path := "Service.kt"
	absolute := filepath.Join(root, path)
	content := "fun changed() {\n  fun nested() {}\n  println(1)\n}\n\nfun unchanged() {}\n"
	if err := os.WriteFile(absolute, []byte(content), 0600); err != nil {
		t.Fatal(err)
	}
	workspace := index.NewWorkspace(root)
	outerEnd := strings.Index(content, "\n\n")
	nestedStart := strings.Index(content, "fun nested")
	nestedEnd := strings.Index(content, "\n  println")
	unchangedStart := strings.Index(content, "fun unchanged")
	workspace.ReplaceAnalysis(path, analyzer.Analysis{Symbols: []analyzer.Symbol{
		{ID: "changed", Name: "changed", Start: 0, End: outerEnd, Position: 4},
		{ID: "nested", Name: "nested", Start: nestedStart, End: nestedEnd, Position: nestedStart + 4},
		{ID: "unchanged", Name: "unchanged", Start: unchangedStart, End: len(content) - 1, Position: unchangedStart + 4},
	}})
	changed := report.Position{Path: path, Name: "changed", Line: 1, Offset: 5}
	results := [][]report.Entry{{{Type: "entrypoint", Origin: changed, Entrypoint: changed}}}
	uriPath := filepath.ToSlash(absolute)
	if !strings.HasPrefix(uriPath, "/") {
		uriPath = "/" + uriPath
	}
	uri := (&url.URL{Scheme: "file", Path: uriPath}).String()
	for _, line := range []int{1, 3, 4} {
		got := cursorPosition(root, uri, line, 0, workspace, results)
		if got == nil || *got != changed {
			t.Fatalf("line %d: got %#v, want changed", line, got)
		}
	}
	for _, line := range []int{2, 5, 6} {
		if got := cursorPosition(root, uri, line, 0, workspace, results); got != nil {
			t.Fatalf("line %d should have no selected change: %#v", line, got)
		}
	}
}
