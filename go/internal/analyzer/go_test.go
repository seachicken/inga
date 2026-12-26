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
	if len(result.Symbols) != 3 || len(result.References) != 3 {
		t.Fatalf("unexpected analysis: %#v", result)
	}
	if result.References[1].Target != result.Symbols[0].ID {
		t.Fatalf("method reference did not resolve: %#v", result.References[1])
	}
}
