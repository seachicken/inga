//go:build integration

package index

import (
	"io"
	"os"
	"path/filepath"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
)

func Test_IntegrationTypeScriptFrontendHTTPImpact(t *testing.T) {
	root := t.TempDir()
	files := map[string]string{
		"frontend/package.json": `{}`,
		"frontend/client.ts": `import api from 'axios';
export function load() { return fetch('/items/42'); }
export function save() { return api.post('http://localhost:8080/items/42', {}); }
export function unrelated() { return fetch('/other'); }`,
		"frontend/page.ts": `import {load, save} from './client';
export function Page() { return [load(), save()]; }`,
	}
	for path, content := range files {
		absolute := filepath.Join(root, path)
		if err := os.MkdirAll(filepath.Dir(absolute), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(absolute, []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
	}
	analyses, err := analyzer.TypeScriptProject(root, []string{"frontend/client.ts", "frontend/page.ts"}, nil, io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	workspace := NewWorkspace(root)
	workspace.SetHTTPConnections(map[string]map[string]bool{"backend": {"frontend": true}})
	backend := "backend/src/main/java/Controller.java"
	workspace.ReplaceAnalysis(backend, analyzer.Analysis{Symbols: []analyzer.Symbol{
		{ID: "get", Name: "get", Start: 1, End: 10, HTTPRoutes: []analyzer.HTTPRoute{{Method: "GET", Path: "/items/{id}"}}},
		{ID: "post", Name: "post", Start: 11, End: 20, HTTPRoutes: []analyzer.HTTPRoute{{Method: "POST", Path: "/items/{id}"}}},
	}})
	for path, analysis := range analyses {
		workspace.ReplaceAnalysis(path, analysis)
	}
	for _, scenario := range []struct {
		start          int
		want, unwanted string
	}{{2, "load", "save"}, {12, "save", "load"}} {
		got := map[string]bool{}
		for _, loc := range workspace.Locations(workspace.Impact(backend, scenario.start, scenario.start+1)) {
			got[loc.Symbol.Name] = true
		}
		if !got[scenario.want] || !got["Page"] || got[scenario.unwanted] || got["unrelated"] {
			t.Errorf("unexpected impact: %v", got)
		}
	}
}
