package analyzer

import (
	"encoding/json"
	"strings"
)

// Each adapter converts a library-specific call into the shared HTTP model.
type typeScriptHTTPClient struct {
	hint  string
	match func(tsHTTPNode, map[string]string) (HTTPRoute, bool)
}
type tsHTTPNode map[string]any

func (n tsHTTPNode) child(key string) tsHTTPNode { value, _ := n[key].(map[string]any); return value }
func (n tsHTTPNode) text(key string) string      { value, _ := n[key].(string); return value }
func (n tsHTTPNode) items(key string) []tsHTTPNode {
	values, _ := n[key].([]any)
	var result []tsHTTPNode
	for _, value := range values {
		if node, ok := value.(map[string]any); ok {
			result = append(result, node)
		}
	}
	return result
}
func (n tsHTTPNode) literal() string {
	switch n.text("kindName") {
	case "StringLiteral", "NoSubstitutionTemplateLiteral":
		return n.text("text")
	}
	return ""
}
func (n tsHTTPNode) identifier() string { return n.text("escapedText") }
func (n tsHTTPNode) property(key string) (tsHTTPNode, bool) {
	for _, p := range n.items("properties") {
		if name := p.child("name"); name.identifier() == key || name.literal() == key {
			return p.child("initializer"), true
		}
	}
	return nil, false
}
func staticHTTPMethod(method string) string {
	switch strings.ToUpper(method) {
	case "GET", "POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS":
		return strings.ToUpper(method)
	}
	return ""
}
func fetchHTTPClient(n tsHTTPNode, _ map[string]string) (HTTPRoute, bool) {
	expr := n.child("expression")
	if expr.identifier() != "fetch" && !(expr.child("expression").identifier() == "window" && expr.child("name").identifier() == "fetch") {
		return HTTPRoute{}, false
	}
	args := n.items("arguments")
	if len(args) == 0 {
		return HTTPRoute{}, true
	}
	method := "GET"
	if len(args) > 1 {
		if args[1].text("kindName") != "ObjectLiteralExpression" {
			return HTTPRoute{}, true
		}
		if value, ok := args[1].property("method"); ok {
			method = staticHTTPMethod(value.literal())
		}
	}
	return HTTPRoute{Method: method, Path: args[0].literal()}, true
}
func axiosHTTPClient(n tsHTTPNode, imports map[string]string) (HTTPRoute, bool) {
	expr := n.child("expression")
	args := n.items("arguments")
	if imports[expr.child("expression").identifier()] != "axios" {
		return HTTPRoute{}, false
	}
	method := staticHTTPMethod(expr.child("name").identifier())
	if method == "" || len(args) == 0 {
		return HTTPRoute{}, true
	}
	return HTTPRoute{Method: method, Path: args[0].literal()}, true
}

var typeScriptHTTPClients = []typeScriptHTTPClient{
	{hint: "fetch", match: fetchHTTPClient},
	{hint: "axios", match: axiosHTTPClient},
}

func typeScriptMayUseHTTP(content string) bool {
	for _, adapter := range typeScriptHTTPClients {
		if strings.Contains(content, adapter.hint) {
			return true
		}
	}
	return false
}

func (f *typeScriptFile) addHTTPCalls(data json.RawMessage) error {
	var root any
	if err := json.Unmarshal(data, &root); err != nil {
		return err
	}
	imports := make(map[string]string)
	walk := func(visit func(tsHTTPNode)) {
		var scan func(any)
		scan = func(v any) {
			switch x := v.(type) {
			case map[string]any:
				visit(x)
				for _, child := range x {
					scan(child)
				}
			case []any:
				for _, child := range x {
					scan(child)
				}
			}
		}
		scan(root)
	}
	walk(func(n tsHTTPNode) {
		if n.text("kindName") == "ImportDeclaration" {
			if name := n.child("importClause").child("name").identifier(); name != "" {
				imports[name] = n.child("moduleSpecifier").literal()
			}
		}
	})
	walk(func(n tsHTTPNode) {
		if n.text("kindName") != "CallExpression" {
			return
		}
		for _, client := range typeScriptHTTPClients {
			route, matched := client.match(n, imports)
			if !matched {
				continue
			}
			if route.Method != "" && route.Path != "" {
				if offset, ok := n["start"].(float64); ok {
					for _, caller := range f.declarationsAt(int(offset)) {
						f.analysis.HTTPCalls = append(f.analysis.HTTPCalls, HTTPCall{Caller: caller, Route: HTTPRoute{Method: route.Method}, URL: route.Path, Position: int(offset)})
					}
				}
			}
			break
		}
	})
	return nil
}
