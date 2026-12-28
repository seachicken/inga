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
	"github.com/seachicken/inga/go/internal/config"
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
	settings, configPath, err := config.Load(*root, *outputPath)
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	if *mode == "server" {
		service := server.New(os.Stdin, os.Stdout)
		previewPath := filepath.Join(*outputPath, ".inga.yml")
		var lastPatch string
		encoded, _ := json.Marshal(settings)
		service.SetConfig(encoded)
		service.OnConfigUpdate = func(raw json.RawMessage) (json.RawMessage, error) {
			var next config.Config
			if err := json.Unmarshal(raw, &next); err != nil {
				return nil, err
			}
			if err := next.Normalize(); err != nil {
				return nil, err
			}
			if err := next.Save(configPath); err != nil {
				return nil, err
			}
			if filepath.Clean(configPath) != filepath.Clean(previewPath) {
				if err := next.Save(previewPath); err != nil {
					return nil, err
				}
			}
			settings = next
			return json.Marshal(settings)
		}
		service.OnModulePaths = func() ([]string, error) {
			files, err := source.Discover(*root, includePatterns, excludePatterns)
			if err != nil {
				return nil, err
			}
			paths := make([]string, 0, len(files))
			for _, file := range files {
				paths = append(paths, file.Path)
			}
			return analyzer.SpringModulePaths(*root, paths), nil
		}

		var currentResults [][]report.Entry
		var activeURI string
		var activeLine int
		service.OnInitialize = func() error {
			if _, err := os.Stat(previewPath); filepath.Clean(configPath) != filepath.Clean(previewPath) || os.IsNotExist(err) {
				if err := settings.Save(previewPath); err != nil {
					return err
				}
			}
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
			lastPatch = patch
			var initial []report.Position
			if uri != "" {
				line := 0
				if uri == activeURI {
					line = activeLine
				}
				if target := activePosition(*root, uri, line, currentResults); target != nil {
					initial = append(initial, *target)
				}
			}
			return report.TrackAnalysisWithProgress(*outputPath, initial, func(update func([]report.Position)) error {
				_, results, err := analyzeWithProgress(*root, *home, strings.NewReader(patch), includePatterns, excludePatterns, settings, update)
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
		service.OnConfigUpdated = func() {
			if lastPatch != "" {
				if err := service.OnDiffChanged(lastPatch, ""); err != nil {
					fmt.Fprintln(os.Stderr, err)
				}
			}
		}
		err = service.Run()
	} else {
		err = run(*root, *home, *patch, *outputPath, os.Stdin, os.Stdout, includePatterns, excludePatterns, settings)
	}
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}

func run(root, home, patch, outputPath string, stdin io.Reader, stdout io.Writer, include, exclude []string, settings config.Config) error {
	var input io.Reader = strings.NewReader(patch)
	if patch == "-" {
		input = stdin
	}
	symbols, results, err := analyze(root, home, input, include, exclude, settings)
	if err != nil {
		return err
	}
	if err := report.Write(outputPath, results); err != nil {
		return err
	}
	return json.NewEncoder(stdout).Encode(symbols)
}

func analyze(root, home string, input io.Reader, include, exclude []string, settings config.Config) ([]string, [][]report.Entry, error) {
	return analyzeWithProgress(root, home, input, include, exclude, settings, nil)
}

func analyzeWithProgress(root, home string, input io.Reader, include, exclude []string, settings config.Config, update func([]report.Position)) ([]string, [][]report.Entry, error) {
	ranges, err := diff.Parse(input)
	if err != nil {
		return nil, nil, err
	}

	files, err := source.Discover(root, include, exclude)
	if err != nil {
		return nil, nil, err
	}
	workspace := index.NewWorkspace(root)
	workspace.SetHTTPConnections(settings.Connections())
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
	var typeScriptChanges []diff.Range
	for _, changed := range ranges {
		switch selected[changed.Path] {
		case source.Go:
			hasGo = true
		case source.Java, source.Kotlin:
			hasJVM = true
		case source.TypeScript:
			typeScriptChanges = append(typeScriptChanges, changed)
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
	if len(typeScriptChanges) > 0 {
		var paths []string
		for _, file := range files {
			if file.Language == source.TypeScript {
				paths = append(paths, file.Path)
			}
		}
		analyses, err := analyzer.TypeScriptProject(root, paths, typeScriptChanges, os.Stderr)
		if err != nil {
			return nil, nil, err
		}
		for path, analysis := range analyses {
			workspace.ReplaceAnalysis(path, analysis)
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
		if (language != source.Java && language != source.Go && language != source.Kotlin && language != source.TypeScript) || !filepath.IsLocal(changed.Path) {
			continue
		}
		content, err := os.ReadFile(filepath.Join(root, changed.Path))
		if err != nil {
			return nil, nil, err
		}
		rangeOffsets := position.UTF16Range
		if language == source.Go {
			rangeOffsets = position.ByteRange
		} else if language == source.TypeScript {
			rangeOffsets = position.UTF16TrimmedRange
		}
		start, end, err := rangeOffsets(string(content), changed.Start, changed.End)
		if err != nil {
			return nil, nil, err
		}
		if update != nil {
			var targets []report.Position
			for _, location := range workspace.ChangedLocations(changed.Path, start, end) {
				line, column := position.LineColumn(string(content), location.Symbol.Position, language != source.Go)
				targets = append(targets, report.Position{Path: location.Path, Name: location.Symbol.Name, Line: line, Offset: column})
			}
			update(targets)
		}
		impacts, connections := workspace.ImpactTrace(changed.Path, start, end)
		ids := make([]string, 0, len(impacts))
		for _, impact := range impacts {
			affected[impact.ID] = struct{}{}
			ids = append(ids, impact.ID, impact.Origin)
		}
		origin := report.Position{Path: changed.Path, Line: changed.Start, Offset: 1}
		entries, err := impactEntries(root, workspace.Locations(ids), impacts, connections, origin)
		if err != nil {
			return nil, nil, err
		}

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

// impactEntries maps the reverse graph to the report's existing service and
// connection records, keeping each service's origins local to its card.
func impactEntries(root string, locations []index.LocatedSymbol, impacts []index.ImpactedSymbol, connections []index.ServiceConnection, changed report.Position) ([]report.Entry, error) {
	type declaration struct {
		location index.LocatedSymbol
		position report.Position
	}
	declarations := make(map[string][]declaration)
	for _, location := range locations {
		data, err := os.ReadFile(filepath.Join(root, location.Path))
		if err != nil {
			return nil, err
		}
		line, column := position.LineColumn(string(data), location.Symbol.Position, filepath.Ext(location.Path) != ".go")
		declarations[location.Symbol.ID] = append(declarations[location.Symbol.ID], declaration{location, report.Position{Path: location.Path, Name: location.Symbol.Name, Line: line, Offset: column}})
	}
	var entries []report.Entry
	for _, impact := range impacts {
		origins := []report.Position{changed}
		if impact.Origin != "" {
			origins = nil
			for _, source := range declarations[impact.Origin] {
				if impact.OriginPath == "" || source.location.Path == impact.OriginPath {
					origins = append(origins, source.position)
				}
			}
		}
		for _, target := range declarations[impact.ID] {
			for _, origin := range origins {
				entries = append(entries, report.Entry{Type: "entrypoint", Origin: origin, Entrypoint: target.position, Service: serviceName(root, target.location.ServiceRoot), HTTPRoutes: target.location.Symbol.HTTPRoutes})
			}
		}
	}
	for _, connection := range connections {
		for _, caller := range declarations[connection.Caller] {
			for _, target := range declarations[connection.Target] {
				entries = append(entries, report.Entry{Type: "connection", Origin: target.position, Entrypoint: caller.position})
			}
		}
	}
	sort.Slice(entries, func(i, j int) bool {
		a, b := entries[i], entries[j]
		if a.Entrypoint.Path != b.Entrypoint.Path {
			return a.Entrypoint.Path < b.Entrypoint.Path
		}
		if a.Entrypoint.Line != b.Entrypoint.Line {
			return a.Entrypoint.Line < b.Entrypoint.Line
		}
		if a.Type != b.Type {
			return a.Type < b.Type
		}
		if a.Origin.Path != b.Origin.Path {
			return a.Origin.Path < b.Origin.Path
		}
		if a.Origin.Line != b.Origin.Line {
			return a.Origin.Line < b.Origin.Line
		}
		return a.Origin.Offset < b.Origin.Offset
	})
	return entries, nil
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

// JVM service IDs must use the same workspace-relative names as configuration.
func serviceName(root, module string) string {
	if module == "" {
		return root
	}
	return module
}
