package analyzer

import (
	"fmt"
	"go/ast"
	"go/token"
	"go/types"
	"path/filepath"
	"sort"

	"golang.org/x/tools/go/packages"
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

// GoPackages type-checks Go packages under root and extracts references for
// each source file using module-qualified symbol identities.
func GoPackages(root string, includeTests bool) (map[string]Analysis, error) {
	root, err := filepath.Abs(root)
	if err != nil {
		return nil, err
	}
	config := &packages.Config{
		Dir:   root,
		Mode:  packages.LoadSyntax,
		Tests: includeTests,
	}
	loaded, err := packages.Load(config, "./...")
	if err != nil {
		return nil, err
	}
	analyses := make(map[string]Analysis)
	for _, pkg := range loaded {
		if len(pkg.Errors) > 0 {
			return nil, fmt.Errorf("load package %s: %s", pkg.PkgPath, pkg.Errors[0])
		}
		for _, file := range pkg.Syntax {
			name := pkg.Fset.Position(file.Pos()).Filename
			relative, err := filepath.Rel(root, name)
			if err != nil {
				return nil, err
			}
			if !filepath.IsLocal(relative) {
				continue
			}
			path := filepath.ToSlash(relative)
			if _, exists := analyses[path]; exists {
				continue
			}
			analyses[path] = Go(file, pkg.Fset, pkg.TypesInfo)
		}
	}
	implementations := goInterfaceImplementations(loaded)
	for path, analysis := range analyses {
		for _, reference := range analysis.References {
			for _, target := range implementations[reference.Target] {
				analysis.References = append(analysis.References, Reference{
					Caller: reference.Caller, Target: target, Position: reference.Position,
				})
			}
		}
		analyses[path] = analysis
	}
	return analyses, nil
}

// goInterfaceImplementations maps interface methods to possible concrete
// implementations declared in the analyzed packages.
func goInterfaceImplementations(packages []*packages.Package) map[string][]string {
	var interfaces []*types.Interface
	var concrete []*types.Named
	seen := make(map[*types.Named]bool)
	for _, pkg := range packages {
		for _, name := range pkg.Types.Scope().Names() {
			object, ok := pkg.Types.Scope().Lookup(name).(*types.TypeName)
			if !ok || object.IsAlias() {
				continue
			}
			named, ok := object.Type().(*types.Named)
			if !ok || seen[named] {
				continue
			}
			seen[named] = true
			if iface, ok := named.Underlying().(*types.Interface); ok {
				if iface.IsMethodSet() && iface.NumMethods() > 0 {
					interfaces = append(interfaces, iface)
				}
			} else {
				concrete = append(concrete, named)
			}
		}
	}

	sets := make(map[string]map[string]bool)
	for _, iface := range interfaces {
		for _, named := range concrete {
			pointer := types.NewPointer(named)
			if !types.Implements(pointer, iface) {
				continue
			}
			methods := types.NewMethodSet(pointer)
			for i := 0; i < iface.NumMethods(); i++ {
				method := iface.Method(i)
				selection := methods.Lookup(method.Pkg(), method.Name())
				if selection == nil {
					continue
				}
				key, target := goSymbolID(method), goSymbolID(selection.Obj())
				if key == "" || target == "" || key == target {
					continue
				}
				if sets[key] == nil {
					sets[key] = make(map[string]bool)
				}
				sets[key][target] = true
			}
		}
	}
	result := make(map[string][]string)
	for key, targets := range sets {
		for target := range targets {
			result[key] = append(result[key], target)
		}
		sort.Strings(result[key])
	}
	return result
}
