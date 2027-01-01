package index

import (
	"crypto/sha256"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"sync"

	"github.com/seachicken/inga/go/internal/analyzer"
	"github.com/seachicken/inga/go/internal/ast"
	"github.com/seachicken/inga/go/internal/source"
)

// Workspace updates cached ASTs when source contents change.
type Workspace struct {
	mu               sync.Mutex
	root             string
	index            *Index
	hashes           map[string][sha256.Size]byte
	references       *References
	symbols          map[string][]analyzer.Symbol
	javaAnalyses     map[string]analyzer.JavaAnalysis
	kotlinAnalyses   map[string]analyzer.KotlinAnalysis
	hierarchyDirty   bool
	httpCalls        map[string][]analyzer.HTTPCall
	springHTTPGroups map[string][]analyzer.SpringHTTPGroup
	services         map[string]analyzer.SpringService
	connections      map[string]map[string]bool
}

func NewWorkspace(root string) *Workspace {
	return &Workspace{
		root:             root,
		httpCalls:        make(map[string][]analyzer.HTTPCall),
		springHTTPGroups: make(map[string][]analyzer.SpringHTTPGroup),
		index:            New(),
		hashes:           make(map[string][sha256.Size]byte),
		references:       NewReferences(),
		symbols:          make(map[string][]analyzer.Symbol),
		javaAnalyses:     make(map[string]analyzer.JavaAnalysis),
		kotlinAnalyses:   make(map[string]analyzer.KotlinAnalysis),
	}
}

// SetHTTPConnections replaces explicit service topology and invalidates resolved edges.
func (w *Workspace) SetHTTPConnections(connections map[string]map[string]bool) {
	w.mu.Lock()
	defer w.mu.Unlock()
	w.connections = connections
	w.hierarchyDirty = true
}

func (w *Workspace) Get(path string) (json.RawMessage, bool) {
	return w.index.Get(path)
}

// RetainJVMFiles drops deleted or excluded files and prior diff-specific analyses.
// Update checks content hashes for the remaining JVM files.
func (w *Workspace) RetainJVMFiles(files []source.File) {
	w.mu.Lock()
	defer w.mu.Unlock()
	keep := make(map[string]bool, len(files))
	for _, file := range files {
		keep[file.Path] = true
	}
	for path := range w.symbols {
		if !keep[path] {
			w.remove(path)
		}
	}
}

func (w *Workspace) remove(path string) {
	w.index.Remove(path)
	w.references.Replace(path, nil)
	delete(w.symbols, path)
	delete(w.httpCalls, path)
	delete(w.springHTTPGroups, path)
	delete(w.hashes, path)
	delete(w.javaAnalyses, path)
	delete(w.kotlinAnalyses, path)
	w.hierarchyDirty = true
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
		w.remove(path)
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
			kotlinAnalysis := analyzer.KotlinWithSource(root, string(content))
			analysis = kotlinAnalysis.Analysis
			w.kotlinAnalyses[path] = kotlinAnalysis
			w.hierarchyDirty = true
		}
	}
	w.index.Replace(path, data)
	w.references.Replace(path, analysis.References)
	w.symbols[path] = analysis.Symbols
	w.httpCalls[path] = analysis.HTTPCalls
	w.springHTTPGroups[path] = analysis.SpringHTTPGroups
	w.hashes[path] = hash
	return nil
}

// Impact returns the symbols affected by a changed source range.
func (w *Workspace) Impact(path string, start, end int) []string {
	w.mu.Lock()
	defer w.mu.Unlock()
	return w.references.Impact(w.changedSymbols(path, start, end))
}

// changedSymbols updates resolved references and returns declarations touched by a range.
// The caller must hold w.mu.
func (w *Workspace) changedSymbols(path string, start, end int) []string {
	if w.hierarchyDirty {
		references := append(analyzer.JavaHierarchy(w.javaAnalyses), analyzer.KotlinHierarchy(w.kotlinAnalyses)...)
		paths := make([]string, 0, len(w.symbols))
		for path := range w.symbols {
			paths = append(paths, path)
		}
		w.services = analyzer.HTTPServices(w.root, paths)
		references = append(references, analyzer.ResolveHTTPCalls(w.symbols, analyzer.ApplySpringHTTPGroups(w.httpCalls, w.springHTTPGroups, w.services), w.services, w.connections)...)
		w.references.Replace("", references)
		w.hierarchyDirty = false
	}
	return analyzer.ChangedSymbols(w.symbols[path], start, end)
}

// ImpactedSymbol associates a reachable declaration with the symbol from which
// the impact originates in its local service. OriginPath identifies the actual
// changed file when the origin is a declaration selected by a diff range.
type ImpactedSymbol struct{ ID, Origin, OriginPath string }

// ServiceConnection connects a calling declaration to the affected declaration
// in another service.
type ServiceConnection struct{ Caller, Target string }

// ImpactTrace preserves service boundaries while traversing the reverse graph.
func (w *Workspace) ImpactTrace(path string, start, end int) ([]ImpactedSymbol, []ServiceConnection) {
	w.mu.Lock()
	defer w.mu.Unlock()
	changed := w.changedSymbols(path, start, end)
	// A graph with at most one known service cannot cross a service boundary.
	// Avoid building a workspace-wide symbol map for every changed range in
	// this common case.
	var services map[string]string
	var serviceRoot string
	for _, service := range w.services {
		if service.Root == "" {
			continue
		}
		if serviceRoot == "" {
			serviceRoot = service.Root
		} else if service.Root != serviceRoot {
			services = make(map[string]string)
			for file, symbols := range w.symbols {
				for _, symbol := range symbols {
					services[symbol.ID] = w.services[file].Root
				}
			}
			break
		}
	}
	var impacts []ImpactedSymbol
	seenImpacts := make(map[ImpactedSymbol]bool)
	boundaries := make(map[ServiceConnection]bool)
	serviceEdges := make(map[string]map[string]bool)
	// Trace each changed declaration independently. A diff hunk can touch
	// several declarations whose callers (and therefore impacts) differ.
	for _, id := range changed {
		seed := ImpactedSymbol{ID: id, Origin: id, OriginPath: path}
		queue := []ImpactedSymbol{seed}
		visited := map[ImpactedSymbol]bool{seed: true}
		anchors := map[string]ImpactedSymbol{services[id]: seed}
		for head := 0; head < len(queue); head++ {
			current := queue[head]
			if !seenImpacts[current] {
				seenImpacts[current] = true
				impacts = append(impacts, current)
			}
			for _, site := range w.references.sortedCallers(current.ID) {
				callerService, targetService := services[site.Caller], services[current.ID]
				next := ImpactedSymbol{ID: site.Caller, Origin: current.Origin, OriginPath: current.OriginPath}
				if callerService != "" && targetService != "" && callerService != targetService {
					// Preserve the existing acyclic service topology and use
					// the local declaration as the origin in each caller service.
					anchor := ImpactedSymbol{ID: site.Caller, Origin: site.Caller}
					if serviceReaches(serviceEdges, targetService, callerService) {
						if previous, ok := anchors[callerService]; ok {
							anchor = previous
						}
					} else {
						if serviceEdges[callerService] == nil {
							serviceEdges[callerService] = make(map[string]bool)
						}
						serviceEdges[callerService][targetService] = true
						boundaries[ServiceConnection{Caller: site.Caller, Target: current.ID}] = true
					}
					if _, ok := anchors[callerService]; !ok {
						anchors[callerService] = anchor
					}
					next.Origin, next.OriginPath = anchor.Origin, anchor.OriginPath
				}
				if !visited[next] {
					visited[next] = true
					queue = append(queue, next)
				}
			}
		}
	}
	connections := make([]ServiceConnection, 0, len(boundaries))
	for connection := range boundaries {
		connections = append(connections, connection)
	}
	sort.Slice(connections, func(i, j int) bool {
		if connections[i].Caller != connections[j].Caller {
			return connections[i].Caller < connections[j].Caller
		}
		return connections[i].Target < connections[j].Target
	})
	return impacts, connections
}

func serviceReaches(edges map[string]map[string]bool, from, to string) bool {
	seen := make(map[string]bool)
	queue := []string{from}
	for len(queue) > 0 {
		current := queue[0]
		queue = queue[1:]
		if current == to {
			return true
		}
		if seen[current] {
			continue
		}
		seen[current] = true
		for next := range edges[current] {
			queue = append(queue, next)
		}
	}
	return false
}

// ReplaceAnalysis indexes an already analyzed source file.
func (w *Workspace) ReplaceAnalysis(path string, analysis analyzer.Analysis) {
	w.mu.Lock()
	defer w.mu.Unlock()
	w.references.Replace(path, analysis.References)
	w.symbols[path] = append([]analyzer.Symbol(nil), analysis.Symbols...)
	w.httpCalls[path] = append([]analyzer.HTTPCall(nil), analysis.HTTPCalls...)
	w.springHTTPGroups[path] = append([]analyzer.SpringHTTPGroup(nil), analysis.SpringHTTPGroups...)
	w.hierarchyDirty = true
}

// LocatedSymbol identifies a declaration within the workspace.
type LocatedSymbol struct {
	Path        string
	Symbol      analyzer.Symbol
	ServiceRoot string
}

// ChangedLocations resolves the declarations in a changed range before tracing
// their references, so live progress can identify the actual analysis targets.
func (w *Workspace) ChangedLocations(path string, start, end int) []LocatedSymbol {
	w.mu.Lock()
	defer w.mu.Unlock()
	wanted := make(map[string]bool)
	for _, id := range w.changedSymbols(path, start, end) {
		wanted[id] = true
	}
	var locations []LocatedSymbol
	for _, symbol := range w.symbols[path] {
		if wanted[symbol.ID] {
			locations = append(locations, LocatedSymbol{Path: path, Symbol: symbol, ServiceRoot: w.services[path].Root})
		}
	}
	return locations
}

// SymbolAt returns the innermost declaration containing the source offset.
func (w *Workspace) SymbolAt(path string, offset int) (analyzer.Symbol, bool) {
	w.mu.Lock()
	defer w.mu.Unlock()
	var selected analyzer.Symbol
	found := false
	var bestLength int
	for _, symbol := range w.symbols[path] {
		for _, span := range analyzer.SymbolRanges(symbol) {
			length := span.End - span.Start
			if span.Start <= offset && offset < span.End && (!found || length < bestLength) {
				selected, found, bestLength = symbol, true, length
			}
		}
	}
	return selected, found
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
				result = append(result, LocatedSymbol{Path: path, Symbol: symbol, ServiceRoot: w.services[path].Root})
			}
		}
	}
	return result
}
