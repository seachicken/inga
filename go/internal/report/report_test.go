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

func Test_TrackAnalysisReportsSymbolTargets(t *testing.T) {
	directory := t.TempDir()
	first := Position{Path: "main.go", Name: "first", Line: 3, Offset: 6}
	second := Position{Path: "main.go", Name: "second", Line: 8, Offset: 6}
	path := filepath.Join(directory, "progress.json")
	read := func() (bool, []Position) {
		data, err := os.ReadFile(path)
		if err != nil {
			return false, nil
		}
		var progress struct {
			Analyzing bool       `json:"analyzing"`
			Positions []Position `json:"positions"`
		}
		if err := json.Unmarshal(data, &progress); err != nil {
			t.Fatal(err)
		}
		return progress.Analyzing, progress.Positions
	}
	err := trackAnalysisWithProgress(directory, 0, []Position{first}, func(update func([]Position)) error {
		deadline := time.Now().Add(2 * time.Second)
		for time.Now().Before(deadline) {
			if active, positions := read(); active && reflect.DeepEqual(positions, []Position{first}) {
				update([]Position{second})
				if active, positions := read(); !active || !reflect.DeepEqual(positions, []Position{second}) {
					return errors.New("updated target was not published")
				}
				return nil
			}
			time.Sleep(time.Millisecond)
		}
		return errors.New("initial target was not published")
	})
	if err != nil {
		t.Fatal(err)
	}
	if active, positions := read(); active || len(positions) != 0 {
		t.Fatalf("progress targets remained after analysis: %v %v", active, positions)
	}
}

func Test_WriteAnalysisResultReplacesInitialLoading(t *testing.T) {
	directory := t.TempDir()
	if err := WriteProgress(directory, true); err != nil {
		t.Fatal(err)
	}
	path := filepath.Join(directory, "progress.json")
	for _, result := range []struct {
		err  error
		want string
	}{
		{errors.New("missing dependency"), `{"analyzing":false,"error":"missing dependency"}`},
		{nil, `{"analyzing":false}`},
	} {
		if err := WriteAnalysisResult(directory, result.err); err != nil {
			t.Fatal(err)
		}
		if data, err := os.ReadFile(path); err != nil || string(data) != result.want {
			t.Fatalf("unexpected progress: %s, %v", data, err)
		}
	}
}
