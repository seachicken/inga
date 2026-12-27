package source

import (
	"os"
	"path/filepath"
	"reflect"
	"testing"
)

func Test_DiscoverFiltersSourceFiles(t *testing.T) {
	root := t.TempDir()
	for _, name := range []string{
		"app/index.js", "app/App.test.jsx", "app/pom.xml", "app/module.mjs", "app/node_modules/dependency/index.js",
		"src/main.java", "src/Main.kt", "src/index.ts", "src/main.go", "src/main_test.go",
		".git/ignored.ts", ".inga/generated.java",
	} {
		target := filepath.Join(root, name)
		if err := os.MkdirAll(filepath.Dir(target), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(target, nil, 0644); err != nil {
			t.Fatal(err)
		}
	}

	got, err := Discover(root, []string{"app/**", "*.java", "*.kt", "*.ts", "*.go"}, []string{"**/*.test.(js|jsx)", "*_test.go"})
	if err != nil {
		t.Fatal(err)
	}
	want := []File{
		{Path: "app/index.js", Language: TypeScript},
		{Path: "app/module.mjs", Language: TypeScript},
		{Path: "src/Main.kt", Language: Kotlin},
		{Path: "src/index.ts", Language: TypeScript},
		{Path: "src/main.go", Language: Go},
		{Path: "src/main.java", Language: Java},
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_DiscoverInvalidPattern(t *testing.T) {
	if _, err := Discover(t.TempDir(), []string{"("}, nil); err == nil {
		t.Fatal("expected invalid pattern error")
	}
}
