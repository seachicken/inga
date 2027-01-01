package analyzer

import (
	"slices"
	"strings"

	"github.com/seachicken/inga/go/internal/ast"
)

const springAnnotationsPackage = "org.springframework.web.bind.annotation."

// attachSpringRoutes attaches HTTP mappings to existing method symbols, keeping
// the reverse reference graph independent of the web framework.
func attachSpringRoutes(root *ast.Node, symbols []Symbol) {
	imports := make(map[string]string)
	wildcard := false
	var scanImports func(*ast.Node)
	scanImports = func(node *ast.Node) {
		if node == nil {
			return
		}
		if node.Type == "IMPORT" || node.Type == "IMPORT_DIRECTIVE" {
			name, alias, hasAlias := strings.Cut(node.QualifiedName, " as ")
			if !hasAlias {
				alias = name[strings.LastIndex(name, ".")+1:]
			}
			if name == springAnnotationsPackage+"*" {
				wildcard = true
			}
			imports[alias] = name
		}
		for _, child := range node.Children {
			scanImports(child)
		}
	}
	scanImports(root)
	annotationName := func(node *ast.Node) string {
		name := node.Name
		if node.Type == "ANNOTATION_ENTRY" {
			for _, child := range node.Children {
				if child != nil && child.Type == "CONSTRUCTOR_CALLEE" {
					for _, t := range child.Children {
						if t != nil {
							name = kotlinTypeName(t)
						}
					}
					break
				}
			}
		}
		if imported := imports[name]; imported != "" {
			return imported
		}
		if !strings.Contains(name, ".") && wildcard {
			return springAnnotationsPackage + name
		}
		return name
	}
	byPosition := make(map[int]int)
	for i, symbol := range symbols {
		byPosition[symbol.Position] = i
	}
	var visit func(*ast.Node, []string, []string, []SourceRange, bool)
	visit = func(node *ast.Node, basePaths, baseMethods []string, ranges []SourceRange, controller bool) {
		if node == nil {
			return
		}
		annotations := springAnnotations(node)
		if javaClass(node) || node.Type == "OBJECT_DECLARATION" {
			controller = false
			basePaths, baseMethods, ranges = []string{""}, []string{"ANY"}, nil
			for _, annotation := range annotations {
				name := annotationName(annotation)
				switch name {
				case springAnnotationsPackage + "RestController", "org.springframework.stereotype.Controller":
					controller = true
					ranges = append(ranges, springRange(annotation))
				case springAnnotationsPackage + "RequestMapping":
					basePaths, baseMethods = springMapping(annotation, "ANY")
					ranges = append(ranges, springRange(annotation))
				}
			}
		}
		if controller && (node.Type == "METHOD" || node.Type == "FUN") {
			pos := node.Position
			if node.Type == "FUN" {
				pos = node.TextOffset
			}
			if i, ok := byPosition[pos]; ok && symbols[i].Name == node.Name {
				for _, annotation := range annotations {
					name := annotationName(annotation)
					if !strings.HasPrefix(name, springAnnotationsPackage) {
						continue
					}
					method := springHTTPMethod(strings.TrimPrefix(name, springAnnotationsPackage))
					if method == "" {
						continue
					}
					paths, methods := springMapping(annotation, method)
					methods = combineSpringMethods(baseMethods, methods)
					for _, base := range basePaths {
						for _, path := range paths {
							for _, verb := range methods {
								route := HTTPRoute{Method: verb, Path: springPath(base, path)}
								duplicate := false
								for _, existing := range symbols[i].HTTPRoutes {
									if existing == route {
										duplicate = true
										break
									}
								}
								if !duplicate {
									symbols[i].HTTPRoutes = append(symbols[i].HTTPRoutes, route)
								}
							}
						}
					}
				}
				if len(symbols[i].HTTPRoutes) > 0 {
					symbols[i].MappingRanges = append([]SourceRange(nil), ranges...)
				}
			}
			return
		}
		for _, child := range node.Children {
			visit(child, basePaths, baseMethods, ranges, controller)
		}
	}
	visit(root, nil, nil, nil, false)
}

func springAnnotations(node *ast.Node) []*ast.Node {
	var result []*ast.Node
	for _, child := range node.Children {
		if child == nil || (child.Type != "MODIFIERS" && child.Type != "MODIFIER_LIST") {
			continue
		}
		for _, annotation := range child.Children {
			if annotation != nil && (annotation.Type == "ANNOTATION" || annotation.Type == "ANNOTATION_ENTRY") {
				result = append(result, annotation)
			}
		}
	}
	return result
}

func springRange(node *ast.Node) SourceRange {
	if node.TextRange != nil {
		return SourceRange{node.TextRange.Start, node.TextRange.End}
	}
	return SourceRange{node.Start, node.End}
}

func springHTTPMethod(name string) string {
	switch name {
	case "RequestMapping":
		return "ANY"
	case "GetMapping":
		return "GET"
	case "PostMapping":
		return "POST"
	case "PutMapping":
		return "PUT"
	case "PatchMapping":
		return "PATCH"
	case "DeleteMapping":
		return "DELETE"
	}
	return ""
}

func springMapping(annotation *ast.Node, method string) ([]string, []string) {
	paths, methods := []string{""}, []string{method}
	for _, arg := range springAnnotationArguments(annotation) {
		key, value := springAnnotationArgument(arg)
		switch key {
		case "value", "path", "url":
			paths = springValues(value, false)
		case "method":
			methods = springValues(value, true)
			if len(methods) == 0 {
				for _, v := range springValues(value, false) {
					switch v {
					case "GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS", "TRACE":
						methods = append(methods, v)
					}
				}
			}
		}
	}
	return paths, methods
}

func springAnnotationArguments(annotation *ast.Node) []*ast.Node {
	if annotation.Type != "ANNOTATION_ENTRY" {
		return annotation.Children
	}
	for _, child := range annotation.Children {
		if child != nil && child.Type == "VALUE_ARGUMENT_LIST" {
			return child.Children
		}
	}
	return nil
}

func springAnnotationArgument(arg *ast.Node) (string, *ast.Node) {
	if arg == nil {
		return "", nil
	}
	key, value := "value", arg
	if arg.Type == "ASSIGNMENT" && len(arg.Children) == 2 && arg.Children[0] != nil {
		key, value = arg.Children[0].Name, arg.Children[1]
	}
	if arg.Type == "VALUE_ARGUMENT" && len(arg.Children) > 0 {
		value = arg.Children[len(arg.Children)-1]
		if first := arg.Children[0]; first != nil && first.Type == "VALUE_ARGUMENT_NAME" && len(first.Children) > 0 && first.Children[0] != nil {
			key = first.Children[0].Name
		}
	}
	return key, value
}

func springValues(node *ast.Node, method bool) []string {
	if node == nil {
		return nil
	}
	switch node.Type {
	case "NEW_ARRAY", "COLLECTION_LITERAL_EXPRESSION":
		var values []string
		for _, child := range node.Children {
			if v := springValues(child, method); len(v) > 0 {
				values = append(values, v...)
			} else {
				return nil
			}
		}
		return values
	case "STRING_LITERAL":
		if !method {
			return []string{node.Name}
		}
	case "STRING_TEMPLATE":
		if !method {
			var value strings.Builder
			for _, child := range node.Children {
				if child == nil || child.Type != "LITERAL_STRING_TEMPLATE_ENTRY" {
					return nil
				}
				value.WriteString(child.Name)
			}
			return []string{value.String()}
		}
	case "MEMBER_SELECT", "IDENTIFIER", "DOT_QUALIFIED_EXPRESSION", "REFERENCE_EXPRESSION":
		if method {
			name := node.Name
			if node.Type == "DOT_QUALIFIED_EXPRESSION" && len(node.Children) > 0 && node.Children[len(node.Children)-1] != nil {
				name = node.Children[len(node.Children)-1].Name
			}
			switch name {
			case "GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS", "TRACE":
				return []string{name}
			}
		}
	}
	return nil
}

func springPath(base, path string) string {
	if path == "" {
		return "/" + strings.TrimPrefix(base, "/")
	}
	if base == "" {
		return "/" + strings.TrimPrefix(path, "/")
	}
	return "/" + strings.TrimPrefix(strings.TrimRight(base, "/")+"/"+strings.TrimLeft(path, "/"), "/")
}

// Spring combines nonempty method conditions from the class and handler.
func combineSpringMethods(base, method []string) []string {
	if len(base) == 0 || len(method) == 0 {
		return nil
	}
	if slices.Contains(base, "ANY") {
		return method
	}
	if slices.Contains(method, "ANY") {
		return base
	}
	result := slices.Clone(base)
	for _, verb := range method {
		if !slices.Contains(result, verb) {
			result = append(result, verb)
		}
	}
	return result
}
