package analyzer

import (
	"os"
	"path/filepath"
	"testing"
)

func Test_HTTPServicesInSharedDirectory(t *testing.T) {
	root := t.TempDir()
	for _, marker := range []string{"backend/pom.xml", "backend/shared/package.json"} {
		path := filepath.Join(root, marker)
		if err := os.MkdirAll(filepath.Dir(path), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, nil, 0600); err != nil {
			t.Fatal(err)
		}
	}
	paths := []string{"backend/shared/A.java", "backend/shared/B.kt", "backend/shared/client.ts", "backend/shared/other.ts"}
	services := HTTPServices(root, paths)
	for _, path := range paths[:2] {
		if got := services[path].Root; got != "backend" {
			t.Errorf("%s: got %q; want backend", path, got)
		}
	}
	for _, path := range paths[2:] {
		if got := services[path].Root; got != "backend/shared" {
			t.Errorf("%s: got %q; want backend/shared", path, got)
		}
	}
}
