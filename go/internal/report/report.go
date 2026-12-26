// Package report writes the report format consumed by Inga's UI.
package report

import (
	"encoding/json"
	"os"
	"path/filepath"
)

type Position struct {
	Path   string `json:"path"`
	Name   string `json:"name"`
	Line   int    `json:"line"`
	Offset int    `json:"offset"`
}

type Entry struct {
	Type       string   `json:"type"`
	Origin     Position `json:"origin"`
	Entrypoint Position `json:"entrypoint"`
	Service    string   `json:"service"`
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
