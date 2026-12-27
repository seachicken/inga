// Package report writes the report format consumed by Inga's UI.
package report

import (
	"encoding/json"
	"errors"
	"os"
	"path/filepath"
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

func WriteProgress(directory string, analyzing bool) error {
	data, err := json.Marshal(struct {
		Analyzing bool `json:"analyzing"`
	}{analyzing})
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
	started := make(chan error, 1)
	timer := time.AfterFunc(delay, func() {
		started <- WriteProgress(directory, true)
	})
	analysisErr := analyze()
	if timer.Stop() {
		return analysisErr
	}
	return errors.Join(analysisErr, <-started, WriteProgress(directory, false))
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
