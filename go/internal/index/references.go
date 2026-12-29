package index

import (
	"slices"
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
	sorted  map[string][]CallSite
}

func NewReferences() *References {
	return &References{
		files:   make(map[string][]analyzer.Reference),
		targets: make(map[string]map[string][]CallSite),
		sorted:  make(map[string][]CallSite),
	}
}

// Replace atomically replaces all references contributed by a source file.
func (r *References) Replace(path string, references []analyzer.Reference) {
	r.mu.Lock()
	defer r.mu.Unlock()

	for _, previous := range r.files[path] {
		delete(r.sorted, previous.Target)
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
		delete(r.sorted, reference.Target)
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
	return slices.Clone(r.sortedCallers(target))
}

// sortedCallers returns a read-only snapshot for internal graph traversal.
// Replace invalidates cached snapshots when their targets change.
func (r *References) sortedCallers(target string) []CallSite {
	r.mu.Lock()
	defer r.mu.Unlock()
	if sites, ok := r.sorted[target]; ok {
		return sites
	}

	var sites []CallSite
	for _, fileSites := range r.targets[target] {
		sites = append(sites, fileSites...)
	}
	if len(sites) > 1 {
		sort.Slice(sites, func(i, j int) bool {
			if sites[i].Path != sites[j].Path {
				return sites[i].Path < sites[j].Path
			}
			return sites[i].Position < sites[j].Position
		})
	}
	if len(sites) != 0 {
		r.sorted[target] = sites
	}
	return sites
}

// Impact returns all symbols that can reach any changed symbol through
// resolved calls, including the changed symbols themselves.
func (r *References) Impact(changed []string) []string {
	r.mu.RLock()
	defer r.mu.RUnlock()

	visited := make(map[string]struct{})
	queue := make([]string, 0, len(changed))
	for _, symbol := range changed {
		if _, exists := visited[symbol]; !exists {
			visited[symbol] = struct{}{}
			queue = append(queue, symbol)
		}
	}

	for head := 0; head < len(queue); head++ {
		for _, sites := range r.targets[queue[head]] {
			for _, site := range sites {
				if _, exists := visited[site.Caller]; exists {
					continue
				}
				visited[site.Caller] = struct{}{}
				queue = append(queue, site.Caller)
			}
		}
	}
	sort.Strings(queue)
	return queue
}
