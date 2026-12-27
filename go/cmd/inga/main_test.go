package main

import (
	"os"
	"path/filepath"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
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
	entries, err := impactEntries(root, workspace.Locations(ids), impacts, connections, report.Position{Path: users, Line: 1, Offset: 1})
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
		if entry.Service == "users" && entry.Origin.Path != users {
			t.Errorf("incorrect users origin: %+v", entry)
		}
	}
	if count != 1 {
		t.Fatalf("got %d connections", count)
	}
}
