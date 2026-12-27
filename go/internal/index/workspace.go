package index

import (
	"crypto/sha256"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"sync"

	"github.com/seachicken/inga/go/internal/analyzer"
	"github.com/seachicken/inga/go/internal/ast"
)

// Workspace updates cached ASTs when source contents change.
type Workspace struct {
	mu             sync.Mutex
	root           string
	index          *Index
	hashes         map[string][sha256.Size]byte
	references     *References
	symbols        map[string][]analyzer.Symbol
	javaAnalyses   map[string]analyzer.JavaAnalysis
	kotlinAnalyses map[string]analyzer.KotlinAnalysis
	hierarchyDirty bool
	httpCalls      map[string][]analyzer.HTTPCall
}

func NewWorkspace(root string) *Workspace {
	return &Workspace{
		root:           root,
		httpCalls:      make(map[string][]analyzer.HTTPCall),
		index:          New(),
		hashes:         make(map[string][sha256.Size]byte),
		references:     NewReferences(),
		symbols:        make(map[string][]analyzer.Symbol),
		javaAnalyses:   make(map[string]analyzer.JavaAnalysis),
		kotlinAnalyses: make(map[string]analyzer.KotlinAnalysis),
	}
}

func (w *Workspace) Get(path string) (json.RawMessage, bool) {
	return w.index.Get(path)
}

// Update parses a changed file and preserves its previous AST if parsing fails.
// The parse callback receives an absolute source file path.
func (w *Workspace) Update(path string, parse func(string) (json.RawMessage, error)) error {
	if !filepath.IsLocal(path) {
		return fmt.Errorf("invalid workspace path: %s", path)
	}
	path = filepath.ToSlash(filepath.Clean(path))

	w.mu.Lock()
	defer w.mu.Unlock()

	absolute, err := filepath.Abs(filepath.Join(w.root, path))
	if err != nil {
		return err
	}
	content, err := os.ReadFile(absolute)
	if os.IsNotExist(err) {
		w.index.Remove(path)
		w.references.Replace(path, nil)
		delete(w.symbols, path)
		delete(w.httpCalls, path)
		delete(w.hashes, path)
		delete(w.javaAnalyses, path)
		delete(w.kotlinAnalyses, path)
		w.hierarchyDirty = true
		return nil
	}
	if err != nil {
		return err
	}

	hash := sha256.Sum256(content)
	if previous, ok := w.hashes[path]; ok && previous == hash {
		return nil
	}
	data, err := parse(absolute)
	if err != nil {
		return err
	}

	var analysis analyzer.Analysis
	extension := filepath.Ext(path)
	if extension == ".java" || extension == ".kt" {
		root, err := ast.Decode(data)
		if err != nil {
			return err
		}
		if extension == ".java" {
			javaAnalysis := analyzer.Java(root)
			analysis = javaAnalysis.Analysis
			w.javaAnalyses[path] = javaAnalysis
			w.hierarchyDirty = true
		} else {
			kotlinAnalysis := analyzer.Kotlin(root)
			analysis = kotlinAnalysis.Analysis
			w.kotlinAnalyses[path] = kotlinAnalysis
			w.hierarchyDirty = true
		}
	}
	w.index.Replace(path, data)
	w.references.Replace(path, analysis.References)
	w.symbols[path] = analysis.Symbols
	w.httpCalls[path] = analysis.HTTPCalls
	w.hashes[path] = hash
	return nil
}

// Impact returns the symbols affected by a changed source range.
func (w *Workspace) Impact(path string, start, end int) []string {
	w.mu.Lock()
	defer w.mu.Unlock()
	if w.hierarchyDirty {
		references := append(analyzer.JavaHierarchy(w.javaAnalyses), analyzer.KotlinHierarchy(w.kotlinAnalyses)...)
		references = append(references, analyzer.ResolveHTTPCalls(w.symbols, w.httpCalls)...)
		w.references.Replace("", references)
		w.hierarchyDirty = false
	}
	var changed []string
	for _, symbol := range w.symbols[path] {
		if symbol.Start <= end && symbol.End >= start {
			changed = append(changed, symbol.ID)
			continue
		}
		for _, mapping := range symbol.MappingRanges {
			if mapping.Start <= end && mapping.End >= start {
				changed = append(changed, symbol.ID)
				break
			}
		}
	}
	return w.references.Impact(changed)
}

// ReplaceAnalysis indexes an already analyzed source file.
func (w *Workspace) ReplaceAnalysis(path string, analysis analyzer.Analysis) {
	w.mu.Lock()
	defer w.mu.Unlock()
	w.references.Replace(path, analysis.References)
	w.symbols[path] = append([]analyzer.Symbol(nil), analysis.Symbols...)
	w.httpCalls[path] = append([]analyzer.HTTPCall(nil), analysis.HTTPCalls...)
	w.hierarchyDirty = true
}

// LocatedSymbol identifies a declaration within the workspace.
type LocatedSymbol struct {
	Path   string
	Symbol analyzer.Symbol
}

// Locations returns declarations for the requested symbols.
func (w *Workspace) Locations(ids []string) []LocatedSymbol {
	w.mu.Lock()
	defer w.mu.Unlock()
	wanted := make(map[string]bool, len(ids))
	for _, id := range ids {
		wanted[id] = true
	}
	var result []LocatedSymbol
	for path, symbols := range w.symbols {
		for _, symbol := range symbols {
			if wanted[symbol.ID] {
				result = append(result, LocatedSymbol{Path: path, Symbol: symbol})
			}
		}
	}
	return result
}
