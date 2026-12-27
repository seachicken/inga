package report

import (
	"encoding/json"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"testing"
	"time"

	"github.com/seachicken/inga/go/internal/analyzer"
)

func Test_WriteReport(t *testing.T) {
	directory := t.TempDir()
	entry := Entry{Type: "entrypoint", Origin: Position{Path: "main.go", Name: "main", Line: 3, Offset: 1}, Entrypoint: Position{Path: "main.go", Name: "main", Line: 3, Offset: 1}, Service: ".", HTTPRoutes: []analyzer.HTTPRoute{{Method: "GET", Path: "/users/{id}"}}}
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
	if result.Version != "0.2" || len(result.Results) != 1 || !reflect.DeepEqual(result.Results[0][0], entry) {
		t.Fatalf("unexpected report: %#v", result)
	}
}

func Test_TrackAnalysisSkipsFastWork(t *testing.T) {
	directory := t.TempDir()
	if err := trackAnalysis(directory, time.Hour, func() error { return nil }); err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(filepath.Join(directory, "progress.json")); !os.IsNotExist(err) {
		t.Fatalf("unexpected progress file: %v", err)
	}
}

func Test_TrackAnalysisClearsProgressOnFailure(t *testing.T) {
	directory := t.TempDir()
	failure := errors.New("analysis failed")
	path := filepath.Join(directory, "progress.json")
	err := trackAnalysis(directory, 0, func() error {
		deadline := time.Now().Add(2 * time.Second)
		for time.Now().Before(deadline) {
			if data, err := os.ReadFile(path); err == nil && string(data) == `{"analyzing":true}` {
				return failure
			}
			time.Sleep(time.Millisecond)
		}
		return errors.New("progress was not published")
	})
	if !errors.Is(err, failure) {
		t.Fatal(err)
	}
	if data, err := os.ReadFile(path); err != nil || string(data) != `{"analyzing":false}` {
		t.Fatalf("progress was not cleared: %s, %v", data, err)
	}
}
