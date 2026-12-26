package analyzer

import (
	"go/ast"
	"go/parser"
	"go/token"
	"go/types"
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
	if len(result.Symbols) != 4 {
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
	} {
		if !edges[edge] {
			t.Fatalf("missing edge: %s", edge)
		}
	}
}
