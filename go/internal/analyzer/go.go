package analyzer

import (
	"go/ast"
	"go/token"
	"go/types"
)

// Go extracts declarations and statically resolved references from a
// type-checked Go file. Offsets are byte offsets as defined by go/token.
func Go(file *ast.File, files *token.FileSet, info *types.Info) Analysis {
	var result Analysis

	addDeclaration := func(name *ast.Ident, node ast.Node) {
		id := goSymbolID(info.Defs[name])
		if id == "" {
			return
		}
		result.Symbols = append(result.Symbols, Symbol{
			ID: id, Name: name.Name,
			Start:    files.Position(node.Pos()).Offset,
			End:      files.Position(node.End()).Offset,
			Position: files.Position(name.Pos()).Offset,
		})
		ast.Inspect(node, func(node ast.Node) bool {
			identifier, ok := node.(*ast.Ident)
			if !ok {
				return true
			}
			target := goSymbolID(info.Uses[identifier])
			if target != "" {
				result.References = append(result.References, Reference{
					Caller: id, Target: target,
					Position: files.Position(identifier.Pos()).Offset,
				})
			}
			return true
		})
	}

	for _, declaration := range file.Decls {
		switch declaration := declaration.(type) {
		case *ast.FuncDecl:
			addDeclaration(declaration.Name, declaration)
		case *ast.GenDecl:
			for _, specification := range declaration.Specs {
				switch specification := specification.(type) {
				case *ast.TypeSpec:
					addDeclaration(specification.Name, specification)
				case *ast.ValueSpec:
					for _, name := range specification.Names {
						addDeclaration(name, specification)
					}
				}
			}
		}
	}
	return result
}

// goSymbolID identifies functions, methods and package-level declarations.
// Local variables and fields do not have a package-wide identity.
func goSymbolID(object types.Object) string {
	if object == nil || object.Pkg() == nil {
		return ""
	}
	if function, ok := object.(*types.Func); ok {
		return function.FullName()
	}
	if object.Parent() == object.Pkg().Scope() {
		switch object.(type) {
		case *types.TypeName, *types.Var, *types.Const:
			return object.Pkg().Path() + "." + object.Name()
		}
	}
	return ""
}
