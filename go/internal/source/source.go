// Package source discovers files that can be analyzed.
package source

import (
	"fmt"
	"io/fs"
	"path"
	"path/filepath"
	"regexp"
	"strings"
)

type Language string

const (
	Go         Language = "go"
	Java       Language = "java"
	Kotlin     Language = "kotlin"
	TypeScript Language = "typescript"
)

type File struct {
	Path     string
	Language Language
}

func languageOf(name string) Language {
	switch path.Ext(name) {
	case ".go":
		return Go
	case ".java":
		return Java
	case ".kt":
		return Kotlin
	case ".js", ".jsx", ".ts", ".tsx", ".mjs", ".cjs", ".mts", ".cts":
		return TypeScript
	default:
		return ""
	}
}

// IsTypeScript reports whether a path has a JavaScript or TypeScript extension.
func IsTypeScript(name string) bool { return languageOf(name) == TypeScript }

// Discover returns workspace-relative source paths in lexical order.
// Patterns retain the existing Inga include/exclude syntax.
func Discover(root string, include, exclude []string) ([]File, error) {
	includes, err := compilePatterns(include)
	if err != nil {
		return nil, fmt.Errorf("include: %w", err)
	}
	excludes, err := compilePatterns(exclude)
	if err != nil {
		return nil, fmt.Errorf("exclude: %w", err)
	}

	var files []File
	err = filepath.WalkDir(root, func(name string, entry fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if entry.IsDir() {
			if name != root && (entry.Name() == ".git" || entry.Name() == ".inga" || entry.Name() == "node_modules") {
				return fs.SkipDir
			}
			return nil
		}
		if !entry.Type().IsRegular() {
			return nil
		}
		language := languageOf(entry.Name())
		if language == "" {
			return nil
		}
		relative, err := filepath.Rel(root, name)
		if err != nil {
			return err
		}
		relative = filepath.ToSlash(relative)
		if (len(includes) == 0 || matches(includes, relative)) && !matches(excludes, relative) {
			files = append(files, File{Path: relative, Language: language})
		}
		return nil
	})
	return files, err
}

func compilePatterns(patterns []string) ([]*regexp.Regexp, error) {
	var compiled []*regexp.Regexp
	for _, pattern := range patterns {
		pattern = strings.TrimSpace(pattern)
		if pattern == "" {
			continue
		}
		// Legacy patterns allow '*' across directories and regex alternation.
		pattern = strings.ReplaceAll(pattern, ".", "\\.")
		pattern = strings.ReplaceAll(pattern, "*", ".+")
		expression, err := regexp.Compile("^" + pattern + "$")
		if err != nil {
			return nil, err
		}
		compiled = append(compiled, expression)
	}
	return compiled, nil
}

func matches(patterns []*regexp.Regexp, name string) bool {
	for _, pattern := range patterns {
		if pattern.MatchString(name) {
			return true
		}
	}
	return false
}
