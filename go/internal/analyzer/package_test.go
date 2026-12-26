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

func Test_GoPackagesIncludesTests(t *testing.T) {
	root := t.TempDir()
	for name, content := range map[string]string{
		"go.mod":           "module example.com/sample\n\ngo 1.24\n",
		"sample.go":        "package sample\nfunc Run() {}\n",
		"sample_test.go":   "package sample\nimport \"testing\"\nfunc Test_Run(t *testing.T) { Run() }\n",
		"external_test.go": "package sample_test\nimport (\"testing\"; \"example.com/sample\")\nfunc Test_ExternalRun(t *testing.T) { sample.Run() }\n",
	} {
		if err := os.WriteFile(filepath.Join(root, name), []byte(content), 0644); err != nil {
			t.Fatal(err)
		}
	}
	analyses, err := GoPackages(root)
	if err != nil {
		t.Fatal(err)
	}
	if len(analyses) != 3 || len(analyses["sample.go"].Symbols) != 1 {
		t.Fatalf("unexpected source files: %#v", analyses)
	}
	for _, path := range []string{"sample_test.go", "external_test.go"} {
		found := false
		for _, reference := range analyses[path].References {
			if reference.Target == "example.com/sample.Run" {
				found = true
			}
		}
		if !found {
			t.Errorf("missing test reference in %s: %#v", path, analyses[path])
		}
	}
}

func Test_GoPackagesResolvesInterfaceImplementations(t *testing.T) {
	root := t.TempDir()
	for name, content := range map[string]string{
		"go.mod": "module example.com/sample\n\ngo 1.24\n",
		"api/api.go": `package api
 type Runner interface { Run(); Stop() }
 func Handle(r Runner) { r.Run() }`,
		"impl/impl.go": `package impl
 type Pointer struct{}
 func (*Pointer) Run() {}
 func (*Pointer) Stop() {}
 type Value struct{}
 func (Value) Run() {}
 func (Value) Stop() {}
 type Incomplete struct{}
 func (Incomplete) Run() {}`,
	} {
		path := filepath.Join(root, name)
		if err := os.MkdirAll(filepath.Dir(path), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(content), 0644); err != nil {
			t.Fatal(err)
		}
	}
	analyses, err := GoPackages(root)
	if err != nil {
		t.Fatal(err)
	}
	targets := map[string]bool{}
	for _, ref := range analyses["api/api.go"].References {
		if ref.Caller == "example.com/sample/api.Handle" {
			targets[ref.Target] = true
		}
	}
	for _, target := range []string{"(*example.com/sample/impl.Pointer).Run", "(example.com/sample/impl.Value).Run"} {
		if !targets[target] {
			t.Errorf("missing implementation %s: %v", target, targets)
		}
	}
	if targets["(example.com/sample/impl.Incomplete).Run"] {
		t.Errorf("included incomplete implementation: %v", targets)
	}
}
