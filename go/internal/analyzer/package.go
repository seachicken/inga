package analyzer

import (
	"fmt"
	"path/filepath"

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
		Dir:  root,
		Mode: packages.LoadSyntax,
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
			analyses[filepath.ToSlash(relative)] = Go(file, pkg.Fset, pkg.TypesInfo)
		}
	}
	return analyses, nil
}
