//go:build integration

package index

import (
	"io"
	"os"
	"path/filepath"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
	"github.com/seachicken/inga/go/internal/diff"
	"github.com/seachicken/inga/go/internal/position"
)

func Test_IntegrationTypeScriptResolvesTypedMethodsAndAliasedImports(t *testing.T) {
	root := t.TempDir()
	files := map[string]string{
		"tsconfig.json":       `{"compilerOptions":{"target":"ES2020","module":"commonjs","moduleResolution":"node","jsx":"react-jsx","baseUrl":".","paths":{"@domain/*":["src/domain/*"]},"allowJs":true},"include":["src/**/*"]}`,
		"src/domain/value.ts": "export class Repository {\n  value() { return 1 }\n}\nexport const compute = () => new Repository().value();\n",
		"src/feature.ts":      "import { compute as calculate } from '@domain/value';\nimport { legacy } from './legacy';\nimport fallback from './default';\nexport const result = () => calculate() + legacy() + fallback();\n",
		"src/default.ts":      "export default () => 1;\n",
		"src/legacy.js":       "export function legacy() { return 1; }\n",
		"src/ui.tsx":          "import { result } from './feature';\nexport function App() { return <button onClick={() => result()}>click</button> }\n",
		"src/consumer.js":     "import { result } from './feature';\nexport function read() { return result(); }\n",
		"src/noise.ts":        "export const compute = () => 99;\nexport function unrelated() { return compute(); }\n",
	}
	var paths []string
	for path, content := range files {
		absolute := filepath.Join(root, path)
		if err := os.MkdirAll(filepath.Dir(absolute), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(absolute, []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
		if path != "tsconfig.json" {
			paths = append(paths, path)
		}
	}
	changes := []diff.Range{{Path: "src/domain/value.ts", Start: 2, End: 2}, {Path: "src/legacy.js", Start: 1, End: 1}, {Path: "src/default.ts", Start: 1, End: 1}}
	analyses, err := analyzer.TypeScriptProject(root, paths, changes, io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	workspace := NewWorkspace(root)
	for path, analysis := range analyses {
		workspace.ReplaceAnalysis(path, analysis)
	}
	for _, change := range changes {
		start, end, err := position.UTF16TrimmedRange(files[change.Path], change.Start, change.End)
		if err != nil {
			t.Fatal(err)
		}
		locations := workspace.Locations(workspace.Impact(change.Path, start, end))
		got := make(map[string]bool)
		for _, location := range locations {
			got[location.Path+":"+location.Symbol.Name] = true
			if location.Path == "src/noise.ts" {
				t.Errorf("unrelated declaration affected: %+v", location)
			}
		}
		for _, want := range []string{"src/feature.ts:result", "src/ui.tsx:button", "src/consumer.js:read"} {
			if !got[want] {
				t.Errorf("%s: missing %s, got %v", change.Path, want, got)
			}
		}
		if change.Path == "src/domain/value.ts" && !got["src/domain/value.ts:compute"] {
			t.Errorf("typed method call did not resolve: %v", got)
		}
	}
}

func Test_IntegrationTypeScriptAndJavaScriptFieldImpact(t *testing.T) {
	root := t.TempDir()
	files := map[string]string{
		"tsconfig.json": `{"compilerOptions":{"allowJs":true},"include":["**/*"]}`,
		"fields.ts":     "export type Request = {\n topic: string;\n brokerId: string;\n};\nexport function readTopic(r: Request) { return r.topic; }\nexport function readBroker(r: Request) { return r.brokerId; }\nexport function handler(r: Request) { return readBroker(r); }\n",
		"fields.js":     "export const options = {\n topic: 'a',\n brokerId: 'b'\n};\nexport function readTopic() { return options.topic; }\nexport function readBroker() { return options.brokerId; }\nexport function handler() { return readBroker(); }\n",
	}
	for path, content := range files {
		if err := os.WriteFile(filepath.Join(root, path), []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
	}
	changes := []diff.Range{{Path: "fields.ts", Start: 3, End: 3}, {Path: "fields.js", Start: 3, End: 3}}
	analyses, err := analyzer.TypeScriptProject(root, []string{"fields.ts", "fields.js"}, changes, io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	workspace := NewWorkspace(root)
	for path, analysis := range analyses {
		workspace.ReplaceAnalysis(path, analysis)
	}
	for _, change := range changes {
		start, end, err := position.UTF16TrimmedRange(files[change.Path], 3, 3)
		if err != nil {
			t.Fatal(err)
		}
		got := map[string]bool{}
		for _, location := range workspace.Locations(workspace.Impact(change.Path, start, end)) {
			got[location.Symbol.Name] = true
		}
		for _, want := range []string{"brokerId", "readBroker", "handler"} {
			if !got[want] {
				t.Errorf("%s missing %s: %v", change.Path, want, got)
			}
		}
		if len(got) != 3 {
			t.Errorf("%s unexpected impact: %v", change.Path, got)
		}
	}
}

func Test_IntegrationTypeScriptAndJavaScriptCallbackObjectImpact(t *testing.T) {
	root := t.TempDir()
	files := map[string]string{
		"tsconfig.json": `{"compilerOptions":{"allowJs":true},"include":["**/*"]}`,
		"callbacks.ts":  "export function changed() { return 1; }\nexport function setup() { const callbacks = { onClick() { return changed(); } }; return callbacks; }\n",
		"legacy.js":     "export function changedJs() { return 1; }\nexport function setupJs() { const callbacks = { onClick() { return changedJs(); } }; return callbacks; }\n",
	}
	for path, content := range files {
		if err := os.WriteFile(filepath.Join(root, path), []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
	}
	changes := []diff.Range{{Path: "callbacks.ts", Start: 1, End: 1}, {Path: "legacy.js", Start: 1, End: 1}}
	analyses, err := analyzer.TypeScriptProject(root, []string{"callbacks.ts", "legacy.js"}, changes, io.Discard)
	if err != nil {
		t.Fatal(err)
	}
	workspace := NewWorkspace(root)
	for path, analysis := range analyses {
		workspace.ReplaceAnalysis(path, analysis)
	}
	for _, change := range changes {
		start, end, err := position.UTF16TrimmedRange(files[change.Path], 1, 1)
		if err != nil {
			t.Fatal(err)
		}
		got := map[string]bool{}
		for _, location := range workspace.Locations(workspace.Impact(change.Path, start, end)) {
			got[location.Symbol.Name] = true
			if location.Path != change.Path {
				t.Errorf("unrelated callback impacted: %+v", location)
			}
		}
		setup := "setup"
		if change.Path == "legacy.js" {
			setup = "setupJs"
		}
		for _, want := range []string{"onClick", "callbacks", setup} {
			if !got[want] {
				t.Errorf("%s missing %s: %v", change.Path, want, got)
			}
		}
	}
}
