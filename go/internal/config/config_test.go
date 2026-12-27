package config

import (
	"os"
	"path/filepath"
	"reflect"
	"testing"
)

func Test_ServiceConnections(t *testing.T) {
	root := t.TempDir()
	output := filepath.Join(root, "out")
	initial := Config{Servers: []Server{{Path: "services/orders/", Clients: []Client{{Path: "services/api/"}}}}}
	if err := initial.Normalize(); err != nil {
		t.Fatal(err)
	}
	if err := initial.Save(filepath.Join(output, ".inga.yml")); err != nil {
		t.Fatal(err)
	}
	got, path, err := Load(root, output)
	if err != nil || path != filepath.Join(output, ".inga.yml") || !reflect.DeepEqual(initial, got) {
		t.Fatalf("got %v %s %v", got, path, err)
	}
	if err := os.WriteFile(filepath.Join(root, ".inga.yml"), []byte("servers:\n  - path: services/billing/\n    clients:\n      - path: services/api/\n"), 0600); err != nil {
		t.Fatal(err)
	}
	got, path, err = Load(root, output)
	if err != nil || path != filepath.Join(root, ".inga.yml") || !reflect.DeepEqual(got.Connections(), map[string]map[string]bool{"services/billing": {"services/api": true}}) {
		t.Fatalf("got %v %s %v", got, path, err)
	}
}
