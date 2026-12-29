package analyzer

import (
	"context"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"slices"
	"sort"
	"strconv"
	"strings"
	"unicode/utf16"

	"github.com/seachicken/inga/go/internal/diff"
	"github.com/seachicken/inga/go/internal/parser"
	"github.com/seachicken/inga/go/internal/position"
)

type typeScriptDeclaration struct {
	Symbol
	kind   string
	lookup *parser.TypeScriptPosition
}

type typeScriptLocation struct {
	file *typeScriptFile
	pos  *parser.TypeScriptPosition
}

type typeScriptFile struct {
	path         string
	content      string
	lineStarts   []int
	length       int
	jsxIndexed   bool
	declarations []typeScriptDeclaration
	analysis     Analysis
}

func newTypeScriptFile(path, content string) *typeScriptFile {
	file := &typeScriptFile{path: path, content: content, lineStarts: []int{0}}
	for _, character := range content {
		file.length += utf16.RuneLen(character)
		if character == '\n' {
			file.lineStarts = append(file.lineStarts, file.length)
		}
	}
	return file
}

func (f *typeScriptFile) offset(pos parser.TypeScriptPosition) (int, bool) {
	if pos.Line < 1 || pos.Line > len(f.lineStarts) || pos.Offset < 1 {
		return 0, false
	}
	start := f.lineStarts[pos.Line-1]
	end := f.length
	if pos.Line < len(f.lineStarts) {
		end = f.lineStarts[pos.Line] - 1
	}
	value := start + pos.Offset - 1
	return value, value <= end
}

func typeScriptID(path, name string, offset int) string {
	return "typescript:" + path + "#" + name + "@" + strconv.Itoa(offset)
}

// Anonymous default exports do not have a nameSpan in the navigation tree.
// Their default keyword is the reference location understood by tsserver.
func (f *typeScriptFile) declarationPosition(item parser.TypeScriptNavigation) (parser.TypeScriptPosition, bool) {
	if item.NameSpan != nil {
		return item.NameSpan.Start, true
	}
	if item.Text == "default" && len(item.Spans) > 0 {
		start, validStart := f.offset(item.Spans[0].Start)
		end, validEnd := f.offset(item.Spans[0].End)
		if validStart && validEnd && start < end {
			text := string(utf16.Decode(utf16.Encode([]rune(f.content))[start:end]))
			if at := strings.Index(text, "default"); at >= 0 {
				offset := start + len(utf16.Encode([]rune(text[:at])))
				line, column := position.LineColumn(f.content, offset, true)
				return parser.TypeScriptPosition{Line: line, Offset: column}, true
			}
		}
	}
	return parser.TypeScriptPosition{}, false
}

func (f *typeScriptFile) addDeclaration(item parser.TypeScriptNavigation, parent string, parentKind string, local bool) {
	kind := item.Kind
	switch kind {
	case "alias", "const", "let", "var", "local var", "function", "local function", "method", "getter", "setter", "constructor", "class", "interface", "type", "enum", "enum member", "module":
		// These are declarations that can be queried by name in the language service.
	case "property":
		// Class, interface and object-literal members are independently queried.
		switch parentKind {
		case "class", "interface", "type", "const", "let", "var", "local var", "property":
		default:
			kind = ""
		}
	default:
		kind = ""
	}
	if lookup, hasPosition := f.declarationPosition(item); kind != "" && hasPosition && item.Text != "" {
		pos, valid := f.offset(lookup)
		var ranges []SourceRange
		for _, span := range item.Spans {
			start, validStart := f.offset(span.Start)
			end, validEnd := f.offset(span.End)
			if validStart && validEnd && start < end {
				ranges = append(ranges, SourceRange{Start: start, End: end})
			}
		}
		if valid && len(ranges) > 0 {
			id := typeScriptID(f.path, item.Text, pos)
			declaration := typeScriptDeclaration{
				Symbol: Symbol{ID: id, Name: item.Text, Start: ranges[0].Start, End: ranges[0].End, Position: pos, MappingRanges: ranges[1:], Field: kind == "property"},
				kind:   kind, lookup: &lookup,
			}
			f.declarations = append(f.declarations, declaration)
			// A value initialized inside a declaration is part of its execution,
			// even when no other statement reads the local binding.
			if parent != "" && (kind == "const" || kind == "let" || kind == "var" || kind == "local var" || (kind == "property" && local && (parentKind == "const" || parentKind == "let" || parentKind == "var" || parentKind == "local var" || parentKind == "property"))) {
				f.analysis.References = append(f.analysis.References, Reference{Caller: parent, Target: id, Position: pos})
			}
			parent, parentKind = id, kind
			switch kind {
			case "function", "local function", "method", "getter", "setter", "constructor":
				local = true
			}
		}
	}
	for _, child := range item.ChildItems {
		f.addDeclaration(child, parent, parentKind, local)
	}
}

func typeScriptRanges(symbol Symbol) []SourceRange {
	return append([]SourceRange{{Start: symbol.Start, End: symbol.End}}, symbol.MappingRanges...)
}

// TypeScriptChangedSymbols prefers a nested declaration when it covers the
// affected range. An edit spanning a scope and its children can still affect
// the containing declaration as a whole.
func TypeScriptChangedSymbols(symbols []Symbol, start, end int) []string {
	type match struct {
		id   string
		span SourceRange
	}
	var matches []match
	for _, symbol := range symbols {
		for _, span := range typeScriptRanges(symbol) {
			if (span.Start < end && start < span.End) || (start == end && span.Start <= start && start < span.End) {
				matches = append(matches, match{symbol.ID, span})
			}
		}
	}
	var result []string
	seen := make(map[string]bool)
	for _, candidate := range matches {
		covered := false
		for _, other := range matches {
			if other.id == candidate.id || other.span.End-other.span.Start >= candidate.span.End-candidate.span.Start {
				continue
			}
			if candidate.span.Start <= other.span.Start && other.span.End <= candidate.span.End &&
				other.span.Start <= max(start, candidate.span.Start) && min(end, candidate.span.End) <= other.span.End {
				covered = true
				break
			}
		}
		if !covered && !seen[candidate.id] {
			seen[candidate.id] = true
			result = append(result, candidate.id)
		}
	}
	return PreferChangedFields(symbols, result, start, end)
}

// declarationsAt returns the most specific declaration or JSX element enclosing
// a reference. Import aliases are resolved by tsserver and are not callers.
func (f *typeScriptFile) declarationsAt(offset int) []string {
	var result []string
	best := f.length + 1
	for _, declaration := range f.declarations {
		if declaration.kind == "alias" {
			continue
		}
		for _, span := range typeScriptRanges(declaration.Symbol) {
			length := span.End - span.Start
			if span.Start <= offset && offset < span.End && length <= best {
				if length < best {
					result = nil
					best = length
				}
				if !slices.Contains(result, declaration.ID) {
					result = append(result, declaration.ID)
				}
			}
		}
	}
	return result
}

// TypeScriptProject uses the language service's navigation tree and semantic
// reference queries. Only declarations reachable from the edited ranges are
// queried so large projects do not pay for a reference search for every symbol.
func TypeScriptProject(root string, paths []string, changes []diff.Range, stderr io.Writer) (map[string]Analysis, error) {
	root, err := filepath.Abs(root)
	if err != nil {
		return nil, err
	}
	ctx := context.Background()
	service, err := parser.StartTypeScriptServer(ctx, root, stderr)
	if err != nil {
		return nil, err
	}
	defer service.Close()

	var syntaxParser *parser.Process
	defer func() {
		if syntaxParser != nil {
			syntaxParser.Close()
		}
	}()

	absolutePaths := make([]string, len(paths))
	for i, path := range paths {
		absolutePaths[i] = filepath.Join(root, path)
	}
	if err := service.OpenFiles(absolutePaths, root); err != nil {
		return nil, err
	}

	files := make(map[string]*typeScriptFile, len(paths))
	lookup := make(map[string]typeScriptLocation)
	callers := make(map[string][]string)
	for i, path := range paths {
		absolute := absolutePaths[i]
		data, err := os.ReadFile(absolute)
		if err != nil {
			return nil, err
		}
		file := newTypeScriptFile(path, string(data))
		tree, err := service.Navigation(absolute)
		if err != nil {
			return nil, fmt.Errorf("index %s: %w", path, err)
		}
		for _, item := range tree.ChildItems {
			file.addDeclaration(item, "", "", false)
		}

		sort.SliceStable(file.declarations, func(i, j int) bool {
			return file.declarations[i].Position < file.declarations[j].Position
		})
		files[path] = file
		for _, declaration := range file.declarations {
			file.analysis.Symbols = append(file.analysis.Symbols, declaration.Symbol)
			lookup[declaration.ID] = typeScriptLocation{file: file, pos: declaration.lookup}
		}
		for _, reference := range file.analysis.References {
			callers[reference.Target] = append(callers[reference.Target], reference.Caller)
		}
	}

	// Syntax supplements navigation for JSX and type-literal members.
	// Reference resolution remains the responsibility of tsserver.
	ensureSyntax := func(file *typeScriptFile) error {
		if file.jsxIndexed {
			return nil
		}
		file.jsxIndexed = true
		extension := filepath.Ext(file.path)
		needsJSX := extension == ".tsx" || extension == ".jsx" || ((extension == ".js" || extension == ".mjs" || extension == ".cjs") && strings.Contains(file.content, "<"))
		needsFields := false
		for _, declaration := range file.declarations {
			if declaration.kind == "type" {
				needsFields = true
				break
			}
		}
		needsHTTP := typeScriptMayUseHTTP(file.content)
		if !needsJSX && !needsFields && !needsHTTP {
			return nil
		}
		if syntaxParser == nil {
			var err error
			syntaxParser, err = parser.StartTypeScriptParser(ctx, root, stderr)
			if err != nil {
				if !needsJSX && !needsHTTP {
					return nil
				} // Plain TypeScript still works with tsserver alone.
				return err
			}
		}
		ast, err := syntaxParser.Parse(filepath.Join(root, file.path))
		if err != nil {
			return fmt.Errorf("parse TypeScript syntax in %s: %w", file.path, err)
		}
		previous := len(file.declarations)
		if err := file.addSyntaxDeclarations(ast); err != nil {
			return fmt.Errorf("index JSX in %s: %w", file.path, err)
		}
		if needsHTTP {
			if err := file.addHTTPCalls(ast); err != nil {
				return err
			}
		}
		jsx := file.declarations[previous:]
		sort.SliceStable(jsx, func(i, j int) bool { return jsx[i].Position < jsx[j].Position })
		for _, declaration := range jsx {
			file.analysis.Symbols = append(file.analysis.Symbols, declaration.Symbol)
			lookup[declaration.ID] = typeScriptLocation{file: file, pos: declaration.lookup}
		}
		return nil
	}

	var queue []string
	seen := make(map[string]bool)
	enqueue := func(id string) {
		if !seen[id] {
			seen[id] = true
			queue = append(queue, id)
		}
	}
	for _, file := range files {
		if typeScriptMayUseHTTP(file.content) {
			if err := ensureSyntax(file); err != nil {
				return nil, err
			}
			for _, call := range file.analysis.HTTPCalls {
				enqueue(call.Caller)
			}
		}
	}
	for _, change := range changes {
		file := files[change.Path]
		if file == nil {
			continue
		}
		if err := ensureSyntax(file); err != nil {
			return nil, err
		}
		start, end, err := position.UTF16TrimmedRange(file.content, change.Start, change.End)
		if err != nil {
			return nil, err
		}
		for _, id := range TypeScriptChangedSymbols(file.analysis.Symbols, start, end) {
			enqueue(id)
		}
	}
	for head := 0; head < len(queue); head++ {
		id := queue[head]
		for _, caller := range callers[id] {
			enqueue(caller)
		}
		target := lookup[id]
		if target.pos == nil {
			continue // JSX elements are UI entrypoints, not declarations to query.
		}
		references, err := service.References(filepath.Join(root, target.file.path), *target.pos)
		if err != nil {
			return nil, fmt.Errorf("find TypeScript references in %s: %w", target.file.path, err)
		}
		for _, reference := range references {
			if reference.IsDefinition {
				continue
			}
			path, err := filepath.Rel(root, reference.File)
			if err != nil || !filepath.IsLocal(path) {
				continue
			}
			file := files[filepath.ToSlash(path)]
			if file == nil {
				continue
			}
			if err := ensureSyntax(file); err != nil {
				return nil, err
			}
			offset, valid := file.offset(reference.Start)
			if !valid {
				continue
			}
			for _, caller := range file.declarationsAt(offset) {
				if caller != id {
					file.analysis.References = append(file.analysis.References, Reference{Caller: caller, Target: id, Position: offset})
					enqueue(caller)
				}
			}
		}
	}

	analyses := make(map[string]Analysis, len(files))
	for path, file := range files {
		analyses[path] = file.analysis
	}
	return analyses, nil
}
