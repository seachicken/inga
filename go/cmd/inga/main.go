package main

import (
	"context"
	"encoding/json"
	"flag"
	"fmt"
	"io"
	"net/url"
	"os"
	"path/filepath"
	"runtime"
	"sort"
	"strings"

	"github.com/seachicken/inga/go/internal/analyzer"
	"github.com/seachicken/inga/go/internal/diff"
	"github.com/seachicken/inga/go/internal/index"
	"github.com/seachicken/inga/go/internal/parser"
	"github.com/seachicken/inga/go/internal/position"
	"github.com/seachicken/inga/go/internal/report"
	"github.com/seachicken/inga/go/internal/server"
	"github.com/seachicken/inga/go/internal/source"
)

func main() {
	root := flag.String("root-path", ".", "source workspace")
	home := flag.String("inga-home", os.Getenv("INGA_HOME"), "Inga parser installation")
	patch := flag.String("diff", "-", "Git diff or - for stdin")
	outputPath := flag.String("output-path", ".inga", "report directory")
	flag.String("temp-path", ".inga", "temporary directory")
	include := flag.String("include", "", "include patterns")
	exclude := flag.String("exclude", "", "exclude patterns")
	mode := flag.String("mode", "cli", "cli or server")
	flag.Parse()
	includePatterns, excludePatterns := strings.Split(*include, ","), strings.Split(*exclude, ",")
	var err error
	if *mode == "server" {
		service := server.New(os.Stdin, os.Stdout)
		var currentResults [][]report.Entry
		var activeURI string
		var activeLine int
		service.OnInitialize = func() error {
			if err := report.WriteProgress(*outputPath, false); err != nil {
				return err
			}
			if err := report.Write(*outputPath, nil); err != nil {
				return err
			}
			return report.WriteState(*outputPath, nil)
		}
		service.OnDocumentChanged = func(uri string, line int) error {
			activeURI, activeLine = uri, line
			return report.WriteState(*outputPath, activePosition(*root, uri, line, currentResults))
		}
		service.OnDiffChanged = func(patch, uri string) error {
			return report.TrackAnalysis(*outputPath, func() error {
				_, results, err := analyze(*root, *home, strings.NewReader(patch), includePatterns, excludePatterns)
				if err != nil {
					return err
				}
				if err := report.Write(*outputPath, results); err != nil {
					return err
				}
				currentResults = results
				if uri != "" && uri != activeURI {
					activeURI, activeLine = uri, 0
				}
				return report.WriteState(*outputPath, activePosition(*root, activeURI, activeLine, currentResults))
			})
		}
		err = service.Run()
	} else {
		err = run(*root, *home, *patch, os.Stdin, os.Stdout, includePatterns, excludePatterns)
	}
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}

func run(root, home, patch string, stdin io.Reader, stdout io.Writer, include, exclude []string) error {
	var input io.Reader = strings.NewReader(patch)
	if patch == "-" {
		input = stdin
	}
	symbols, _, err := analyze(root, home, input, include, exclude)
	if err != nil {
		return err
	}
	return json.NewEncoder(stdout).Encode(symbols)
}

func analyze(root, home string, input io.Reader, include, exclude []string) ([]string, [][]report.Entry, error) {
	ranges, err := diff.Parse(input)
	if err != nil {
		return nil, nil, err
	}

	files, err := source.Discover(root, include, exclude)
	if err != nil {
		return nil, nil, err
	}
	workspace := index.NewWorkspace(root)
	selected := make(map[string]source.Language, len(files))
	includeGoTests := false
	for _, file := range files {
		selected[file.Path] = file.Language
		if file.Language == source.Go && strings.HasSuffix(file.Path, "_test.go") {
			includeGoTests = true
		}
	}
	hasGo := false
	hasJVM := false
	for _, changed := range ranges {
		switch selected[changed.Path] {
		case source.Go:
			hasGo = true
		case source.Java, source.Kotlin:
			hasJVM = true
		}
	}
	if hasGo {
		analyses, err := analyzer.GoPackages(root, includeGoTests)
		if err != nil {
			return nil, nil, err
		}
		for path, analysis := range analyses {
			if selected[path] == source.Go {
				workspace.ReplaceAnalysis(path, analysis)
			}
		}
	}
	for _, language := range []source.Language{source.Java, source.Kotlin} {
		if !hasJVM {
			continue
		}
		hasFiles := false
		for _, file := range files {
			if file.Language == language {
				hasFiles = true
				break
			}
		}
		if !hasFiles {
			continue
		}
		process, err := parser.StartLanguage(context.Background(), os.Stderr, home, language)
		if err != nil {
			return nil, nil, err
		}
		defer process.Close()

		for _, file := range files {
			if file.Language != language {
				continue
			}
			if err := workspace.Update(file.Path, func(path string) (json.RawMessage, error) {
				return process.ParseFile(language, path, nil)
			}); err != nil {
				return nil, nil, fmt.Errorf("index %s: %w", file.Path, err)
			}
		}

	}

	affected := make(map[string]struct{})
	var results [][]report.Entry
	for _, changed := range ranges {
		language := selected[changed.Path]
		if (language != source.Java && language != source.Go && language != source.Kotlin) || !filepath.IsLocal(changed.Path) {
			continue
		}
		content, err := os.ReadFile(filepath.Join(root, changed.Path))
		if err != nil {
			return nil, nil, err
		}
		rangeOffsets := position.UTF16Range
		if language == source.Go {
			rangeOffsets = position.ByteRange
		}
		start, end, err := rangeOffsets(string(content), changed.Start, changed.End)
		if err != nil {
			return nil, nil, err
		}
		ids := workspace.Impact(changed.Path, start, end)
		for _, symbol := range ids {
			affected[symbol] = struct{}{}
		}
		origin := report.Position{Path: changed.Path, Line: changed.Start, Offset: 1}
		var entries []report.Entry
		for _, location := range workspace.Locations(ids) {
			data, err := os.ReadFile(filepath.Join(root, location.Path))
			if err != nil {
				return nil, nil, err
			}
			line, column := position.LineColumn(string(data), location.Symbol.Position, filepath.Ext(location.Path) != ".go")
			entries = append(entries, report.Entry{
				Type: "entrypoint", Origin: origin,
				Entrypoint: report.Position{Path: location.Path, Name: location.Symbol.Name, Line: line, Offset: column},
				Service:    root,
				HTTPRoutes: location.Symbol.HTTPRoutes,
			})
		}
		sort.Slice(entries, func(i, j int) bool {
			if entries[i].Entrypoint.Path != entries[j].Entrypoint.Path {
				return entries[i].Entrypoint.Path < entries[j].Entrypoint.Path
			}
			return entries[i].Entrypoint.Line < entries[j].Entrypoint.Line
		})
		if len(entries) > 0 {
			results = append(results, entries)
		}
	}

	symbols := make([]string, 0, len(affected))
	for symbol := range affected {
		symbols = append(symbols, symbol)
	}
	sort.Strings(symbols)
	return symbols, results, nil
}

// activePosition matches the edited document to an origin in the current report.
func activePosition(root, uri string, line int, results [][]report.Entry) *report.Position {
	parsed, err := url.Parse(uri)
	if err != nil || parsed.Scheme != "file" {
		return nil
	}
	path := parsed.Path
	if runtime.GOOS == "windows" && len(path) > 2 && path[0] == '/' && path[2] == ':' {
		path = path[1:]
	}
	absoluteRoot, err := filepath.Abs(root)
	if err != nil {
		return nil
	}
	relative, err := filepath.Rel(absoluteRoot, filepath.FromSlash(path))
	if err != nil {
		return nil
	}
	relative = filepath.ToSlash(relative)
	var selected *report.Position
	distance := 0
	for _, group := range results {
		for _, entry := range group {
			if entry.Origin.Path != relative {
				continue
			}
			delta := entry.Origin.Line - line
			if delta < 0 {
				delta = -delta
			}
			if selected == nil || (line > 0 && delta < distance) {
				position := entry.Origin
				selected, distance = &position, delta
			}
		}
	}
	return selected
}
