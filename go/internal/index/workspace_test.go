package index

import (
	"encoding/json"
	"os"
	"path/filepath"
	"testing"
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
