package index

import (
	"crypto/sha256"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"sync"
)

// Workspace updates cached ASTs when source contents change.
type Workspace struct {
	mu     sync.Mutex
	root   string
	index  *Index
	hashes map[string][sha256.Size]byte
}

func NewWorkspace(root string) *Workspace {
	return &Workspace{
		root:   root,
		index:  New(),
		hashes: make(map[string][sha256.Size]byte),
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
		delete(w.hashes, path)
		return nil
	}
	if err != nil {
		return err
	}

	hash := sha256.Sum256(content)
	if previous, ok := w.hashes[path]; ok && previous == hash {
		return nil
	}
	ast, err := parse(absolute)
	if err != nil {
		return err
	}

	w.index.Replace(path, ast)
	w.hashes[path] = hash
	return nil
}
