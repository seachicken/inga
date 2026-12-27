package analyzer

import (
	"encoding/json"
	"strings"
)

// The JavaScript AST parser provides JSX element ranges which are absent from
// the language service's navigation tree. Reference resolution still uses tsserver.
func (f *typeScriptFile) addJSX(data json.RawMessage) error {
	var root any
	if err := json.Unmarshal(data, &root); err != nil {
		return err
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
