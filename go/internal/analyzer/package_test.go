package analyzer

import (
	"os"
	"path/filepath"
	"testing"
)

func Test_GoPackagesResolvesCrossPackageCalls(t *testing.T) {
	root := t.TempDir()
	if err := os.Mkdir(filepath.Join(root, "helper"), 0755); err != nil {
		t.Fatal(err)
	}
	for name, content := range map[string]string{
		"go.mod":           "module example.com/sample\n\ngo 1.24\n",
		"main.go":          "package main\nimport \"example.com/sample/helper\"\nfunc main(){ helper.Run() }\n",
		"helper/helper.go": "package helper\nfunc Run() {}\n",
	} {
		if err := os.WriteFile(filepath.Join(root, name), []byte(content), 0644); err != nil {
			t.Fatal(err)
		}
	}
	analyses, err := GoPackages(root)
	if err != nil {
		t.Fatal(err)
	}
	main := analyses["main.go"]
	helper := analyses["helper/helper.go"]
	if len(main.References) != 1 || len(helper.Symbols) != 1 || main.References[0].Target != helper.Symbols[0].ID {
		t.Fatalf("unexpected cross-package analysis: %#v", analyses)
	}
}
