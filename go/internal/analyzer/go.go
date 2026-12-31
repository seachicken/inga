package analyzer

import (
	"fmt"
	"go/ast"
	"go/token"
	"go/types"
	"path/filepath"
	"sort"

	"golang.org/x/tools/go/packages"
	"golang.org/x/tools/go/types/objectpath"
)

// Go extracts declarations and statically resolved references from a
// type-checked Go file. Offsets are byte offsets as defined by go/token.
func Go(file *ast.File, files *token.FileSet, info *types.Info) Analysis {
	var result Analysis

	var encoder objectpath.Encoder
	ids := make(map[types.Object]string)
	idOf := func(object types.Object) string {
		if object == nil {
			return ""
		}
		if field, ok := object.(*types.Var); ok && field.IsField() {
			object = field.Origin()
		}
		if id, ok := ids[object]; ok {
			return id
		}
		var id string
		if field, ok := object.(*types.Var); ok && field.IsField() {
			if field.Pkg() != nil {
				if path, err := encoder.For(field); err == nil {
					id = field.Pkg().Path() + ".field:" + string(path)
				}
			}
			ids[object] = id
		} else if id = goSymbolID(object); id != "" {
			ids[object] = id
		}
		return id
	}
	offset := func(pos token.Pos) int {
		if sourceFile := files.File(pos); sourceFile != nil {
			return sourceFile.Offset(pos)
		}
		return 0
	}
	addDeclaration := func(object types.Object, node ast.Node, field bool) {
		id := idOf(object)
		if id == "" {
			return
		}
		start, end := node.Pos(), node.End()
		if declaration, ok := node.(*ast.Field); ok {
			if declaration.Doc != nil {
				start = declaration.Doc.Pos()
			}
			if declaration.Comment != nil {
				end = declaration.Comment.End()
			}
		}
		result.Symbols = append(result.Symbols, Symbol{
			ID: id, Name: object.Name(), Field: field,
			Start: offset(start), End: offset(end),
			Position: offset(object.Pos()),
		})
		addReference := func(target types.Object, position token.Pos) {
			if targetID := idOf(target); targetID != "" && targetID != id {
				result.References = append(result.References, Reference{Caller: id, Target: targetID, Position: offset(position)})
			}
		}
		ast.Inspect(node, func(child ast.Node) bool {
			switch child := child.(type) {
			case *ast.Ident:
				addReference(info.Uses[child], child.Pos())
			case *ast.CompositeLit:
				// A positional struct literal references its fields in order.
				// Keyed fields are handled by the identifier references below.
				if typ := info.TypeOf(child); typ != nil {
					if structure, ok := types.Unalias(typ).Underlying().(*types.Struct); ok {
						for i, element := range child.Elts {
							if _, keyed := element.(*ast.KeyValueExpr); !keyed && i < structure.NumFields() {
								addReference(structure.Field(i), element.Pos())
							}
						}
					}
				}
			}
			return true
		})
	}
	var addStructFields func(*ast.StructType, *types.Struct)
	addStructFields = func(node *ast.StructType, structure *types.Struct) {
		if node.Fields == nil || structure == nil {
			return
		}
		index := 0
		for _, field := range node.Fields.List {
			count := max(1, len(field.Names))
			for i := 0; i < count && index < structure.NumFields(); i++ {
				addDeclaration(structure.Field(index), field, true)
				index++
			}
			if nested, ok := field.Type.(*ast.StructType); ok {
				if typ := info.TypeOf(nested); typ != nil {
					if child, ok := typ.Underlying().(*types.Struct); ok {
						addStructFields(nested, child)
					}
				}
			}
		}
	}

	for _, declaration := range file.Decls {
		switch declaration := declaration.(type) {
		case *ast.FuncDecl:
			addDeclaration(info.Defs[declaration.Name], declaration, false)
		case *ast.GenDecl:
			for _, specification := range declaration.Specs {
				switch specification := specification.(type) {
				case *ast.TypeSpec:
					object := info.Defs[specification.Name]
					addDeclaration(object, specification, false)
					if node, ok := specification.Type.(*ast.StructType); ok && object != nil {
						if structure, ok := object.Type().Underlying().(*types.Struct); ok {
							addStructFields(node, structure)
						}
					}
					if node, ok := specification.Type.(*ast.InterfaceType); ok && node.Methods != nil {
						for _, method := range node.Methods.List {
							for _, name := range method.Names {
								addDeclaration(info.Defs[name], method, false)
							}
						}
					}
				case *ast.ValueSpec:
					for _, name := range specification.Names {
						addDeclaration(info.Defs[name], specification, false)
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

	if len(interfaces) == 0 {
		return make(map[string][]string)
	}
	sets := make(map[string]map[string]bool)
	for _, named := range concrete {
		pointer := types.NewPointer(named)
		methods := types.NewMethodSet(pointer)
		for _, iface := range interfaces {
			if methods.Len() < iface.NumMethods() || !types.Implements(pointer, iface) {
				continue
			}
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
