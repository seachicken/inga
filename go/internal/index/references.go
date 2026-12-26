package index

import (
	"sort"
	"sync"

	"github.com/seachicken/inga/go/internal/analyzer"
)

type CallSite struct {
	Path     string
	Caller   string
	Position int
}

// References maintains reverse edges grouped by target and source file.
type References struct {
	mu      sync.RWMutex
	files   map[string][]analyzer.Reference
	targets map[string]map[string][]CallSite
}

func NewReferences() *References {
	return &References{
		files:   make(map[string][]analyzer.Reference),
		targets: make(map[string]map[string][]CallSite),
	}
}

// Replace atomically replaces all references contributed by a source file.
func (r *References) Replace(path string, references []analyzer.Reference) {
	r.mu.Lock()
	defer r.mu.Unlock()

	for _, previous := range r.files[path] {
		byFile := r.targets[previous.Target]
		delete(byFile, path)
		if len(byFile) == 0 {
			delete(r.targets, previous.Target)
		}
	}
	delete(r.files, path)

	if len(references) == 0 {
		return
	}
	r.files[path] = append([]analyzer.Reference(nil), references...)
	for _, reference := range references {
		byFile := r.targets[reference.Target]
		if byFile == nil {
			byFile = make(map[string][]CallSite)
			r.targets[reference.Target] = byFile
		}
		byFile[path] = append(byFile[path], CallSite{
			Path: path, Caller: reference.Caller, Position: reference.Position,
		})
	}
}

// Callers returns direct callers of the given qualified symbol.
func (r *References) Callers(target string) []CallSite {
	r.mu.RLock()
	defer r.mu.RUnlock()

	var sites []CallSite
	for _, fileSites := range r.targets[target] {
		sites = append(sites, fileSites...)
	}
	sort.Slice(sites, func(i, j int) bool {
		if sites[i].Path != sites[j].Path {
			return sites[i].Path < sites[j].Path
		}
		return sites[i].Position < sites[j].Position
	})
	return sites
}
