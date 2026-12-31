// Package report writes the report format consumed by Inga's UI.
package report

import (
	"encoding/json"
	"errors"
	"os"
	"path/filepath"
	"slices"
	"sync"
	"time"

	"github.com/seachicken/inga/go/internal/analyzer"
)

type Position struct {
	Path   string `json:"path"`
	Name   string `json:"name"`
	Line   int    `json:"line"`
	Offset int    `json:"offset"`
}

type Entry struct {
	Type       string               `json:"type"`
	Origin     Position             `json:"origin"`
	Entrypoint Position             `json:"entrypoint"`
	Service    string               `json:"service,omitempty"`
	HTTPRoutes []analyzer.HTTPRoute `json:"httpRoutes,omitempty"`
}

type Report struct {
	Version string    `json:"version"`
	Results [][]Entry `json:"results"`
}

func Write(directory string, results [][]Entry) error {
	if err := os.MkdirAll(directory, 0755); err != nil {
		return err
	}
	if results == nil {
		results = [][]Entry{{}}
	}
	data, err := json.Marshal(Report{Version: "0.2", Results: results})
	if err != nil {
		return err
	}
	return writeFile(directory, "report.json", data)
}

func WriteState(directory string, position *Position) error {
	data, err := json.Marshal(struct {
		DidChange *Position `json:"didChange,omitempty"`
	}{position})
	if err != nil {
		return err
	}
	return writeFile(directory, "state.json", data)
}

// WriteCursorState distinguishes a cursor outside a changed declaration from
// an unavailable edit state. A null value clears the UI's previous highlight.
func WriteCursorState(directory string, position *Position) error {
	data, err := json.Marshal(struct {
		DidChange *Position `json:"didChange"`
	}{position})
	if err != nil {
		return err
	}
	return writeFile(directory, "state.json", data)
}

func WriteProgress(directory string, analyzing bool) error {
	return writeProgress(directory, analyzing, nil)
}

// WriteAnalysisResult clears initial loading and reports analysis errors.
func WriteAnalysisResult(directory string, analysisErr error) error {
	if analysisErr == nil {
		return WriteProgress(directory, false)
	}
	data, err := json.Marshal(struct {
		Analyzing bool   `json:"analyzing"`
		Error     string `json:"error"`
	}{Error: analysisErr.Error()})
	if err != nil {
		return err
	}
	return writeFile(directory, "progress.json", data)
}

func writeProgress(directory string, analyzing bool, positions []Position) error {
	data, err := json.Marshal(struct {
		Analyzing bool       `json:"analyzing"`
		Positions []Position `json:"positions,omitempty"`
	}{analyzing, positions})
	if err != nil {
		return err
	}
	return writeFile(directory, "progress.json", data)
}

// TrackAnalysis publishes progress only for analyses that take at least 300 ms.
func TrackAnalysis(directory string, analyze func() error) error {
	return trackAnalysis(directory, 300*time.Millisecond, analyze)
}

func trackAnalysis(directory string, delay time.Duration, analyze func() error) error {
	return trackAnalysisWithProgress(directory, delay, nil, func(_ func([]Position)) error {
		return analyze()
	})
}

// TrackAnalysisWithProgress includes the current analysis targets when known.
// The update callback is synchronous and must only be used during analyze.
func TrackAnalysisWithProgress(directory string, initial []Position, analyze func(func([]Position)) error) error {
	return trackAnalysisWithProgress(directory, 300*time.Millisecond, initial, analyze)
}

func trackAnalysisWithProgress(directory string, delay time.Duration, initial []Position, analyze func(func([]Position)) error) error {
	var mu sync.Mutex
	positions := slices.Clone(initial)
	var published bool
	var writeErr error
	started := make(chan struct{})
	timer := time.AfterFunc(delay, func() {
		mu.Lock()
		published = true
		writeErr = writeProgress(directory, true, positions)
		mu.Unlock()
		close(started)
	})
	update := func(next []Position) {
		mu.Lock()
		defer mu.Unlock()
		if slices.Equal(positions, next) {
			return
		}
		positions = slices.Clone(next)
		if published {
			writeErr = errors.Join(writeErr, writeProgress(directory, true, positions))
		}
	}
	analysisErr := analyze(update)
	if timer.Stop() {
		return analysisErr
	}
	<-started
	return errors.Join(analysisErr, writeErr, WriteProgress(directory, false))
}

func writeFile(directory, name string, data []byte) error {
	if err := os.MkdirAll(directory, 0755); err != nil {
		return err
	}
	file, err := os.CreateTemp(directory, "."+name+"-*")
	if err != nil {
		return err
	}
	defer os.Remove(file.Name())
	_, err = file.Write(data)
	closeErr := file.Close()
	if err != nil {
		return err
	}
	if closeErr != nil {
		return closeErr
	}
	return os.Rename(file.Name(), filepath.Join(directory, name))
}
