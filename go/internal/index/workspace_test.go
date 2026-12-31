package index

import (
	"encoding/json"
	"os"
	"path/filepath"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
)

func Test_UpdateChangedFile(t *testing.T) {
	root := t.TempDir()
	workspace := NewWorkspace(root)
	path := filepath.Join(root, "A.java")
	calls := 0
	parse := func(path string) (json.RawMessage, error) {
		calls++
		return os.ReadFile(path)
	}

	for _, contents := range []string{`{"name":"A"}`, `{"name":"A"}`, `{"name":"B"}`} {
		if err := os.WriteFile(path, []byte(contents), 0644); err != nil {
			t.Fatal(err)
		}
		if err := workspace.Update("A.java", parse); err != nil {
			t.Fatal(err)
		}
	}
	if calls != 2 {
		t.Fatalf("parsed %d times; want 2", calls)
	}
	ast, ok := workspace.Get("A.java")
	if !ok || string(ast) != `{"name":"B"}` {
		t.Fatalf("unexpected AST: %s", ast)
	}

	if err := os.Remove(path); err != nil {
		t.Fatal(err)
	}
	if err := workspace.Update("A.java", parse); err != nil {
		t.Fatal(err)
	}
	if _, ok := workspace.Get("A.java"); ok {
		t.Fatal("deleted file remains indexed")
	}
}

func Test_ImpactUpdatesWithSource(t *testing.T) {
	root := t.TempDir()
	workspace := NewWorkspace(root)
	write := func(path, data string) {
		t.Helper()
		if err := os.WriteFile(filepath.Join(root, path), []byte(data), 0644); err != nil {
			t.Fatal(err)
		}
	}
	parse := func(path string) (json.RawMessage, error) {
		return os.ReadFile(path)
	}
	write("Service.java", `{"type":"METHOD","fqName":"Service.run","startPos":10,"endPos":40}`)
	write("Controller.java", `{"type":"METHOD","fqName":"Controller.run","startPos":10,"endPos":40,"children":[{"type":"METHOD_INVOCATION","children":[{"type":"MEMBER_SELECT","fqName":"Service.run"}]}]}`)
	for _, path := range []string{"Service.java", "Controller.java"} {
		if err := workspace.Update(path, parse); err != nil {
			t.Fatal(err)
		}
	}
	got := workspace.Impact("Service.java", 20, 25)
	if len(got) != 2 || got[0] != "Controller.run" || got[1] != "Service.run" {
		t.Fatalf("unexpected impact: %v", got)
	}
	write("Controller.java", `{"type":"METHOD","fqName":"Controller.run","startPos":10,"endPos":40}`)
	if err := workspace.Update("Controller.java", parse); err != nil {
		t.Fatal(err)
	}
	got = workspace.Impact("Service.java", 20, 25)
	if len(got) != 1 || got[0] != "Service.run" {
		t.Fatalf("unexpected impact after edit: %v", got)
	}
}

func Test_ImpactFollowsJavaInheritance(t *testing.T) {
	root := t.TempDir()
	workspace := NewWorkspace(root)
	parse := func(path string) (json.RawMessage, error) { return os.ReadFile(path) }
	write := func(path, contents string) {
		t.Helper()
		if err := os.WriteFile(filepath.Join(root, path), []byte(contents), 0644); err != nil {
			t.Fatal(err)
		}
		if err := workspace.Update(path, parse); err != nil {
			t.Fatal(err)
		}
	}
	write("Child.java", `{"type":"CLASS","name":"Child","children":[
		{"type":"IDENTIFIER","name":"Base"},
		{"type":"METHOD","name":"run","fqName":"Child.run","startPos":10,"endPos":40}
	]}`)
	write("Base.java", `{"type":"CLASS","name":"Base","children":[
		{"type":"METHOD","name":"run","fqName":"Base.run","startPos":10,"endPos":40}
	]}`)
	write("Caller.java", `{"type":"METHOD","fqName":"Caller.call","startPos":10,"endPos":40,"children":[
		{"type":"METHOD_INVOCATION","children":[{"type":"MEMBER_SELECT","fqName":"Base.run"}]}
	]}`)
	if got := workspace.Impact("Child.java", 20, 25); len(got) != 3 || got[0] != "Base.run" || got[1] != "Caller.call" || got[2] != "Child.run" {
		t.Fatalf("unexpected virtual dispatch impact: %v", got)
	}
	if err := os.Remove(filepath.Join(root, "Base.java")); err != nil {
		t.Fatal(err)
	}
	if err := workspace.Update("Base.java", parse); err != nil {
		t.Fatal(err)
	}
	if got := workspace.Impact("Child.java", 20, 25); len(got) != 1 || got[0] != "Child.run" {
		t.Fatalf("stale inheritance impact: %v", got)
	}
}

func Test_SymbolAtIncludesAdditionalDeclarationRanges(t *testing.T) {
	workspace := NewWorkspace(t.TempDir())
	workspace.ReplaceAnalysis("sample.ts", analyzer.Analysis{Symbols: []analyzer.Symbol{
		{ID: "outer", Start: 0, End: 100},
		{ID: "overload", Start: 10, End: 20, MappingRanges: []analyzer.SourceRange{{Start: 70, End: 80}}},
	}})
	for _, offset := range []int{15, 75} {
		symbol, ok := workspace.SymbolAt("sample.ts", offset)
		if !ok || symbol.ID != "overload" {
			t.Fatalf("offset %d: got %#v", offset, symbol)
		}
	}
}
