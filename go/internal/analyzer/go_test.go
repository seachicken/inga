package analyzer

import (
	"go/ast"
	"go/parser"
	"go/token"
	"go/types"
	"os"
	"path/filepath"
	"testing"
)

func Test_GoExtractsFunctionsAndCalls(t *testing.T) {
	const code = `package sample
type Service struct{}
func (s *Service) Run() { helper() }
func helper() {}
func Handle(s *Service) { s.Run(); helper() }
`
	files := token.NewFileSet()
	file, err := parser.ParseFile(files, "sample.go", code, 0)
	if err != nil {
		t.Fatal(err)
	}
	info := &types.Info{
		Defs: make(map[*ast.Ident]types.Object),
		Uses: make(map[*ast.Ident]types.Object),
	}
	config := types.Config{}
	if _, err := config.Check("example.com/sample", files, []*ast.File{file}, info); err != nil {
		t.Fatal(err)
	}
	result := Go(file, files, info)
	if len(result.Symbols) != 4 || len(result.References) != 5 {
		t.Fatalf("unexpected analysis: %#v", result)
	}
	want := result.Symbols[1].ID
	for _, reference := range result.References {
		if reference.Target == want && reference.Caller == result.Symbols[3].ID {
			return
		}
	}
	t.Fatalf("method reference did not resolve: %#v", result.References)
}

func Test_GoExtractsPackageDeclarations(t *testing.T) {
	const code = `package sample
const Limit = 10
var Default = Limit
type Item struct { Count int }
func Handle() Item { return Item{Count: Default} }
`
	files := token.NewFileSet()
	file, err := parser.ParseFile(files, "sample.go", code, 0)
	if err != nil {
		t.Fatal(err)
	}
	info := &types.Info{
		Defs: make(map[*ast.Ident]types.Object),
		Uses: make(map[*ast.Ident]types.Object),
	}
	config := types.Config{}
	if _, err := config.Check("example.com/sample", files, []*ast.File{file}, info); err != nil {
		t.Fatal(err)
	}
	result := Go(file, files, info)
	if len(result.Symbols) != 5 {
		t.Fatalf("unexpected symbols: %#v", result.Symbols)
	}
	edges := make(map[string]bool)
	for _, reference := range result.References {
		edges[reference.Caller+"->"+reference.Target] = true
	}
	for _, edge := range []string{
		"example.com/sample.Default->example.com/sample.Limit",
		"example.com/sample.Handle->example.com/sample.Item",
		"example.com/sample.Handle->example.com/sample.Default",
		"example.com/sample.Handle->example.com/sample.field:Item.UF0",
	} {
		if !edges[edge] {
			t.Fatalf("missing edge: %s", edge)
		}
	}
}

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
	analyses, err := GoPackages(root, true)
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
	analyses, err := GoPackages(root, true)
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
	analyses, err := GoPackages(root, true)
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
	api := analyses["api/api.go"]
	for _, symbol := range api.Symbols {
		if symbol.Name == "Run" {
			changed := ChangedSymbols(api.Symbols, symbol.Start, symbol.End)
			if len(changed) != 1 || changed[0] != symbol.ID || !targets[symbol.ID] {
				t.Fatalf("interface method does not resolve independently: %#v; %v", symbol, changed)
			}
			return
		}
	}
	t.Fatal("missing interface method declaration")
}

func Test_GoPackagesFieldReferences(t *testing.T) {
	root := t.TempDir()
	files := map[string]string{
		"go.mod":           "module example.com/sample\n\ngo 1.24\n",
		"model/request.go": "package model\ntype Request struct { Topic string; BrokerID string }\ntype Other struct { BrokerID string }\n",
		"consumer.go":      "package sample\nimport \"example.com/sample/model\"\nfunc Topic(r model.Request) string { return r.Topic }\nfunc Broker(r model.Request) string { return r.BrokerID }\nfunc Other(r model.Other) string { return r.BrokerID }\nfunc Make() model.Request { return model.Request{BrokerID: \"b\"} }\n",
	}
	for path, content := range files {
		if err := os.MkdirAll(filepath.Dir(filepath.Join(root, path)), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(filepath.Join(root, path), []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
	}
	analyses, err := GoPackages(root, true)
	if err != nil {
		t.Fatal(err)
	}
	var fieldID string
	for _, symbol := range analyses["model/request.go"].Symbols {
		if symbol.Field && symbol.Name == "BrokerID" {
			fieldID = symbol.ID
			break
		}
	}
	if fieldID == "" {
		t.Fatal("missing BrokerID")
	}
	got := map[string]bool{}
	for _, ref := range analyses["consumer.go"].References {
		if ref.Target == fieldID {
			got[ref.Caller] = true
		}
	}
	if len(got) != 2 || !got["example.com/sample.Broker"] || !got["example.com/sample.Make"] {
		t.Fatalf("unexpected field callers: %v", got)
	}
}

func Test_GoReferencesInsideFunctionLiterals(t *testing.T) {
	const code = `package sample
func changed() {}
func setup() func() { return func() { changed() } }
func unrelated() {}
`
	files := token.NewFileSet()
	file, err := parser.ParseFile(files, "sample.go", code, 0)
	if err != nil {
		t.Fatal(err)
	}
	info := &types.Info{Defs: make(map[*ast.Ident]types.Object), Uses: make(map[*ast.Ident]types.Object)}
	if _, err := (&types.Config{}).Check("sample", files, []*ast.File{file}, info); err != nil {
		t.Fatal(err)
	}
	for _, reference := range Go(file, files, info).References {
		if reference.Caller == "sample.setup" && reference.Target == "sample.changed" {
			return
		}
	}
	t.Fatal("missing reference within returned function literal")
}
