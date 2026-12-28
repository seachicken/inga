package analyzer

import (
	"encoding/json"
	"strings"

	"github.com/seachicken/inga/go/internal/parser"
	"github.com/seachicken/inga/go/internal/position"
)

// The syntax tree supplements navigation with JSX elements and type-literal
// properties that the language service does not list.
func (f *typeScriptFile) addSyntaxDeclarations(data json.RawMessage) error {
	var root any
	if err := json.Unmarshal(data, &root); err != nil {
		return err
	}
	seen := make(map[string]bool)
	for _, declaration := range f.declarations {
		seen[declaration.ID] = true
	}
	var visit func(any)
	visit = func(value any) {
		switch node := value.(type) {
		case []any:
			for _, child := range node {
				visit(child)
			}
		case map[string]any:
			kind, _ := node["kindName"].(string)
			var tag map[string]any
			switch kind {
			case "JsxElement":
				if opening, ok := node["openingElement"].(map[string]any); ok {
					tag, _ = opening["tagName"].(map[string]any)
				}
			case "JsxSelfClosingElement":
				tag, _ = node["tagName"].(map[string]any)
			}
			if kind == "PropertySignature" {
				nameNode, _ := node["name"].(map[string]any)
				name, _ := nameNode["escapedText"].(string)
				start, startOK := node["start"].(float64)
				end, endOK := node["end"].(float64)
				pos, posOK := nameNode["start"].(float64)
				if name == "" {
					name, _ = nameNode["text"].(string)
				}
				if name != "" && startOK && endOK && posOK {
					id := typeScriptID(f.path, name, int(pos))
					if !seen[id] {
						seen[id] = true
						line, column := position.LineColumn(f.content, int(pos), true)
						f.declarations = append(f.declarations, typeScriptDeclaration{Symbol: Symbol{ID: id, Name: name, Start: int(start), End: int(end), Position: int(pos), Field: true}, kind: "property", lookup: &parser.TypeScriptPosition{Line: line, Offset: column}})
					}
				}
			}
			if tag != nil {
				name := jsxTagName(tag)
				start, startOK := node["start"].(float64)
				end, endOK := node["end"].(float64)
				pos, posOK := tag["start"].(float64)
				if name != "" && startOK && endOK && posOK {
					f.declarations = append(f.declarations, typeScriptDeclaration{
						Symbol: Symbol{ID: typeScriptID(f.path, name, int(pos)), Name: name, Start: int(start), End: int(end), Position: int(pos)},
						kind:   "jsx",
					})
				}
			}
			for _, child := range node {
				visit(child)
			}
		}
	}
	visit(root)
	return nil
}

func jsxTagName(node map[string]any) string {
	if name, ok := node["escapedText"].(string); ok {
		return name
	}
	expression, _ := node["expression"].(map[string]any)
	name, _ := node["name"].(map[string]any)
	if expression != nil && name != nil {
		return strings.Join([]string{jsxTagName(expression), jsxTagName(name)}, ".")
	}
	return ""
}
