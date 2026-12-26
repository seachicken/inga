package report

import (
	"encoding/json"
	"os"
	"path/filepath"
	"testing"
)

func Test_WriteReport(t *testing.T) {
	directory := t.TempDir()
	entry := Entry{Type: "entrypoint", Origin: Position{Path: "main.go", Name: "main", Line: 3, Offset: 1}, Entrypoint: Position{Path: "main.go", Name: "main", Line: 3, Offset: 1}, Service: "."}
	if err := Write(directory, [][]Entry{{entry}}); err != nil {
		t.Fatal(err)
	}
	data, err := os.ReadFile(filepath.Join(directory, "report.json"))
	if err != nil {
		t.Fatal(err)
	}
	var result Report
	if err := json.Unmarshal(data, &result); err != nil {
		t.Fatal(err)
	}
	if result.Version != "0.2" || len(result.Results) != 1 || result.Results[0][0] != entry {
		t.Fatalf("unexpected report: %#v", result)
	}
}
