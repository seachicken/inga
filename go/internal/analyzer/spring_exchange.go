package analyzer

import (
	"strings"

	"github.com/seachicken/inga/go/internal/ast"
)

const springExchangePackage = "org.springframework.web.service.annotation."

// HTTP service methods act as outgoing requests. Normal JVM references connect
// their callers to the declaration, including across source files.
func springExchangeCalls(root *ast.Node, symbols []Symbol) []HTTPCall {
	imports := make(map[string]string)
	wildcard := false
	var scan func(*ast.Node)
	scan = func(n *ast.Node) {
		if n == nil {
			return
		}
		if n.Type == "IMPORT" || n.Type == "IMPORT_DIRECTIVE" {
			name, alias, ok := strings.Cut(n.QualifiedName, " as ")
			if !ok {
				alias = name[strings.LastIndex(name, ".")+1:]
			}
			imports[alias] = name
			if name == springExchangePackage+"*" {
				wildcard = true
			}
		}
		for _, child := range n.Children {
			scan(child)
		}
	}
	scan(root)
	annotationMethod := func(n *ast.Node) string {
		name := n.Name
		if n.Type == "ANNOTATION_ENTRY" {
			for _, child := range n.Children {
				if child != nil && child.Type == "CONSTRUCTOR_CALLEE" {
					for _, typ := range child.Children {
						if typ != nil && typ.Type == "TYPE_REFERENCE" {
							name = kotlinTypeName(typ)
						}
					}
					break
				}
			}
		}
		if imported := imports[name]; imported != "" {
			name = imported
		} else if wildcard && !strings.Contains(name, ".") {
			name = springExchangePackage + name
		}
		if !strings.HasPrefix(name, springExchangePackage) {
			return ""
		}
		switch strings.TrimPrefix(name, springExchangePackage) {
		case "HttpExchange":
			return "ANY"
		case "GetExchange":
			return "GET"
		case "PostExchange":
			return "POST"
		case "PutExchange":
			return "PUT"
		case "PatchExchange":
			return "PATCH"
		case "DeleteExchange":
			return "DELETE"
		}
		return ""
	}
	byPosition := make(map[int]string)
	for _, symbol := range symbols {
		byPosition[symbol.Position] = symbol.ID
	}
	var calls []HTTPCall
	var visit func(*ast.Node, []string, []string)
	visit = func(n *ast.Node, basePaths, baseMethods []string) {
		if n == nil {
			return
		}
		if javaClass(n) || n.Type == "OBJECT_DECLARATION" {
			basePaths, baseMethods = []string{""}, []string{"ANY"}
			for _, a := range springAnnotations(n) {
				if method := annotationMethod(a); method != "" {
					basePaths, baseMethods = springMapping(a, method)
				}
			}
		}
		if n.Type == "METHOD" || n.Type == "FUN" {
			pos := n.Position
			if n.Type == "FUN" {
				pos = n.TextOffset
			}
			if caller := byPosition[pos]; caller != "" {
				name, _, _ := strings.Cut(caller, "-")
				owner := ""
				if i := strings.LastIndex(name, "."); i >= 0 {
					owner = name[:i]
				}
				for _, a := range springAnnotations(n) {
					method := annotationMethod(a)
					if method == "" {
						continue
					}
					paths, methods := springMapping(a, method)
					if len(methods) == 1 && methods[0] == "ANY" {
						methods = baseMethods
					}
					for _, base := range basePaths {
						for _, path := range paths {
							address := springPath(base, path)
							if strings.HasPrefix(path, "http://") || strings.HasPrefix(path, "https://") || strings.HasPrefix(path, "${") {
								address = path
							} else if strings.HasPrefix(base, "http://") || strings.HasPrefix(base, "https://") || strings.HasPrefix(base, "${") {
								address = strings.TrimRight(base, "/") + "/" + strings.TrimLeft(path, "/")
							}
							for _, verb := range methods {
								if verb != "ANY" {
									calls = append(calls, HTTPCall{ExchangeType: owner, Caller: caller, Route: HTTPRoute{Method: verb}, URL: address, Position: pos})
								}
							}
						}
					}
				}
			}
			return
		}
		for _, child := range n.Children {
			visit(child, basePaths, baseMethods)
		}
	}
	visit(root, []string{""}, []string{"ANY"})
	return calls
}
