// Package index stores the current AST for each workspace source file.
package index

import (
	"encoding/json"
	"sync"
)

// Index supports concurrent readers and atomic per-file updates.
// Stored ASTs are copied so callers cannot mutate the index.
type Index struct {
	mu    sync.RWMutex
	files map[string]json.RawMessage
}

func New() *Index {
	return &Index{files: make(map[string]json.RawMessage)}
}

// Replace installs a successfully parsed AST.
func (i *Index) Replace(path string, ast json.RawMessage) {
	i.mu.Lock()
	defer i.mu.Unlock()
	i.files[path] = append(json.RawMessage(nil), ast...)
}

// Get returns the latest stored AST for a path.
func (i *Index) Get(path string) (json.RawMessage, bool) {
	i.mu.RLock()
	defer i.mu.RUnlock()
	ast, found := i.files[path]
	return append(json.RawMessage(nil), ast...), found
}

// Remove discards the AST for a deleted or excluded file.
func (i *Index) Remove(path string) {
	i.mu.Lock()
	defer i.mu.Unlock()
	delete(i.files, path)
}
