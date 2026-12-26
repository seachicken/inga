package main

import (
	"context"
	"encoding/json"
	"flag"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"sort"
	"strings"

	"github.com/seachicken/inga/go/internal/analyzer"
	"github.com/seachicken/inga/go/internal/diff"
	"github.com/seachicken/inga/go/internal/index"
	"github.com/seachicken/inga/go/internal/parser"
	"github.com/seachicken/inga/go/internal/position"
	"github.com/seachicken/inga/go/internal/server"
	"github.com/seachicken/inga/go/internal/source"
)

func main() {
	root := flag.String("root-path", ".", "source workspace")
	home := flag.String("inga-home", os.Getenv("INGA_HOME"), "Inga parser installation")
	patch := flag.String("diff", "-", "Git diff or - for stdin")
	mode := flag.String("mode", "cli", "cli or server")
	flag.Parse()
	var err error
	if *mode == "server" {
		err = server.New(os.Stdin, os.Stdout).Run()
	} else {
		err = run(*root, *home, *patch, os.Stdin, os.Stdout)
	}
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}

func run(root, home, patch string, stdin io.Reader, stdout io.Writer) error {
	var input io.Reader = strings.NewReader(patch)
	if patch == "-" {
		input = stdin
	}
	ranges, err := diff.Parse(input)
	if err != nil {
		return err
	}

	files, err := source.Discover(root, nil, nil)
	if err != nil {
		return err
	}
	workspace := index.NewWorkspace(root)
	hasGo, hasJava := false, false
	for _, changed := range ranges {
		switch filepath.Ext(changed.Path) {
		case ".go":
			hasGo = true
		case ".java":
			hasJava = true
		}
	}
	if hasGo {
		analyses, err := analyzer.GoPackages(root)
		if err != nil {
			return err
		}
		for path, analysis := range analyses {
			workspace.ReplaceAnalysis(path, analysis)
		}
	}
	if hasJava {
		process, err := parser.StartLanguage(context.Background(), os.Stderr, home, source.Java)
		if err != nil {
			return err
		}
		defer process.Close()

		for _, file := range files {
			if file.Language != source.Java {
				continue
			}
			if err := workspace.Update(file.Path, func(path string) (json.RawMessage, error) {
				return process.ParseFile(source.Java, path, nil)
			}); err != nil {
				return fmt.Errorf("index %s: %w", file.Path, err)
			}
		}

	}

	affected := make(map[string]struct{})
	for _, changed := range ranges {
		extension := filepath.Ext(changed.Path)
		if (extension != ".java" && extension != ".go") || !filepath.IsLocal(changed.Path) {
			continue
		}
		content, err := os.ReadFile(filepath.Join(root, changed.Path))
		if err != nil {
			return err
		}
		rangeOffsets := position.UTF16Range
		if extension == ".go" {
			rangeOffsets = position.ByteRange
		}
		start, end, err := rangeOffsets(string(content), changed.Start, changed.End)
		if err != nil {
			return err
		}
		for _, symbol := range workspace.Impact(changed.Path, start, end) {
			affected[symbol] = struct{}{}
		}
	}

	symbols := make([]string, 0, len(affected))
	for symbol := range affected {
		symbols = append(symbols, symbol)
	}
	sort.Strings(symbols)
	return json.NewEncoder(stdout).Encode(symbols)
}
