package analyzer

import (
	"go/ast"
	"go/token"
	"go/types"
)

// Go extracts function declarations and statically resolved calls from a
// type-checked Go file. Offsets are byte offsets as defined by go/token.
func Go(file *ast.File, files *token.FileSet, info *types.Info) Analysis {
	var result Analysis
	for _, declaration := range file.Decls {
		function, ok := declaration.(*ast.FuncDecl)
		if !ok {
			continue
		}
		object, ok := info.Defs[function.Name].(*types.Func)
		if !ok {
			continue
		}
		id := object.FullName()
		result.Symbols = append(result.Symbols, Symbol{
			ID: id, Name: function.Name.Name,
			Start:    files.Position(function.Pos()).Offset,
			End:      files.Position(function.End()).Offset,
			Position: files.Position(function.Name.Pos()).Offset,
		})
		if function.Body == nil {
			continue
		}
		ast.Inspect(function.Body, func(node ast.Node) bool {
			call, ok := node.(*ast.CallExpr)
			if !ok {
				return true
			}
			target := goCallTarget(call.Fun, info)
			if target != nil {
				result.References = append(result.References, Reference{
					Caller: id, Target: target.FullName(),
					Position: files.Position(call.Pos()).Offset,
				})
			}
			return true
		})
	}
	return result
}

func goCallTarget(expression ast.Expr, info *types.Info) *types.Func {
	switch expression := expression.(type) {
	case *ast.Ident:
		object, _ := info.Uses[expression].(*types.Func)
		return object
	case *ast.SelectorExpr:
		object, _ := info.Uses[expression.Sel].(*types.Func)
		return object
	case *ast.IndexExpr:
		return goCallTarget(expression.X, info)
	case *ast.IndexListExpr:
		return goCallTarget(expression.X, info)
	case *ast.ParenExpr:
		return goCallTarget(expression.X, info)
	default:
		return nil
	}
}
