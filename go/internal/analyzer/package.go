package analyzer

import (
	"fmt"
	"go/types"
	"path/filepath"
	"sort"

	"golang.org/x/tools/go/packages"
)

// GoPackages type-checks Go packages under root and extracts references for
// each source file using module-qualified symbol identities.
func GoPackages(root string) (map[string]Analysis, error) {
	root, err := filepath.Abs(root)
	if err != nil {
		return nil, err
	}
	config := &packages.Config{
		Dir:   root,
		Mode:  packages.LoadSyntax,
		Tests: true,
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
