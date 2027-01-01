package analyzer

import (
	"slices"
	"strings"

	"github.com/seachicken/inga/go/internal/ast"
)

const importHTTPServices = "org.springframework.web.service.registry.ImportHttpServices"

type SpringHTTPGroup struct {
	Name     string
	Types    []string
	Packages []string
}

// springHTTPGroups records registrations separately from requests because the
// imports and their HTTP service interfaces commonly live in different files.
func springHTTPGroups(root *ast.Node) []SpringHTTPGroup {
	if root == nil {
		return nil
	}
	imports := make(map[string]string)
	pkg := root.PackageName
	wildcard := false
	var scan func(*ast.Node)
	scan = func(n *ast.Node) {
		if n == nil {
			return
		}
		switch n.Type {
		case "PACKAGE":
			pkg = n.PackageName
		case "IMPORT", "IMPORT_DIRECTIVE":
			name, alias, hasAlias := strings.Cut(n.QualifiedName, " as ")
			if !hasAlias {
				alias = name[strings.LastIndex(name, ".")+1:]
			}
			imports[alias] = name
			if name == "org.springframework.web.service.registry.*" {
				wildcard = true
			}
		}
		for _, child := range n.Children {
			scan(child)
		}
	}
	scan(root)
	qualify := func(name string) string {
		first, rest, _ := strings.Cut(name, ".")
		if imported := imports[first]; imported != "" {
			return imported + strings.TrimPrefix(name, first)
		}
		if rest != "" || pkg == "" {
			return name
		}
		return pkg + "." + name
	}
	var groups []SpringHTTPGroup
	var visit func(*ast.Node)
	visit = func(n *ast.Node) {
		if n == nil {
			return
		}
		if n.Type == "ANNOTATION" || n.Type == "ANNOTATION_ENTRY" {
			name := n.Name
			if n.Type == "ANNOTATION_ENTRY" {
				for _, child := range n.Children {
					if child != nil && child.Type == "CONSTRUCTOR_CALLEE" {
						name = kotlinSupertype(child)
						break
					}
				}
			}
			if name == importHTTPServices || imports[name] == importHTTPServices || (name == "ImportHttpServices" && wildcard && imports[name] == "") {
				group := SpringHTTPGroup{Name: "default"}
				for _, arg := range springAnnotationArguments(n) {
					key, value := springAnnotationArgument(arg)
					switch key {
					case "group":
						if names := springValues(value, false); len(names) == 1 {
							group.Name = names[0]
						} else {
							group.Name = ""
						}
					case "basePackages":
						group.Packages = append(group.Packages, springValues(value, false)...)
					case "value", "types", "basePackageClasses":
						for _, name := range springClassLiterals(value) {
							name = qualify(name)
							if key == "basePackageClasses" {
								if i := strings.LastIndex(name, "."); i >= 0 {
									group.Packages = append(group.Packages, name[:i])
								}
							} else {
								group.Types = append(group.Types, name)
							}
						}
					}
				}
				if group.Name != "" && (len(group.Types) > 0 || len(group.Packages) > 0) {
					groups = append(groups, group)
				}
			}
		}
		for _, child := range n.Children {
			visit(child)
		}
	}
	visit(root)
	return groups
}

func springClassLiterals(node *ast.Node) []string {
	if node == nil {
		return nil
	}
	switch node.Type {
	case "NEW_ARRAY", "COLLECTION_LITERAL_EXPRESSION":
		var types []string
		for _, child := range node.Children {
			types = append(types, springClassLiterals(child)...)
		}
		return types
	case "MEMBER_SELECT", "CLASS_LITERAL_EXPRESSION":
		if len(node.Children) > 0 && (node.Type == "CLASS_LITERAL_EXPRESSION" || node.Name == "class") {
			receiver := node.Children[0]
			if name := springClassName(receiver); name != "" {
				return []string{name}
			}
		}
	}
	return nil
}

func springClassName(node *ast.Node) string {
	if node == nil {
		return ""
	}
	switch node.Type {
	case "IDENTIFIER", "REFERENCE_EXPRESSION":
		return node.Name
	case "MEMBER_SELECT":
		if len(node.Children) > 0 {
			return springClassName(node.Children[0]) + "." + node.Name
		}
	case "DOT_QUALIFIED_EXPRESSION":
		if len(node.Children) == 2 {
			return springClassName(node.Children[0]) + "." + springClassName(node.Children[1])
		}
	}
	return ""
}

// ApplySpringHTTPGroups resolves configured base URLs per application module.
// The cached request declarations are retained for subsequent configuration edits.
func ApplySpringHTTPGroups(calls map[string][]HTTPCall, registrations map[string][]SpringHTTPGroup, services map[string]HTTPService) map[string][]HTTPCall {
	byModule := make(map[string][]SpringHTTPGroup)
	for path, groups := range registrations {
		if len(groups) > 0 {
			module := services[path].Root
			byModule[module] = append(byModule[module], groups...)
		}
	}
	if len(byModule) == 0 {
		return calls
	}
	resolved := make(map[string][]HTTPCall, len(calls))
	for path, file := range calls {
		service := services[path]
		groups := byModule[service.Root]
		if len(groups) == 0 {
			resolved[path] = file
			continue
		}
		for _, call := range file {
			if call.ExchangeType == "" {
				resolved[path] = append(resolved[path], call)
				continue
			}
			raw := resolveSpringProperties(call.URL, service.Properties)
			if !strings.HasPrefix(raw, "/") || strings.HasPrefix(raw, "//") {
				resolved[path] = append(resolved[path], call)
				continue
			}
			var urls []string
			matched := false
			for _, group := range groups {
				if !group.matches(call.ExchangeType) {
					continue
				}
				key := "spring.http.serviceclient." + group.Name + ".base-url"
				base, exists := service.Properties[key]
				if !exists {
					continue
				}
				matched = true
				base = resolveSpringProperties(base, service.Properties)
				if _, host, _ := httpRequestAddress(base); host == "" {
					continue
				}
				address := withSpringBaseURL(raw, base)
				if !slices.Contains(urls, address) {
					urls = append(urls, address)
				}
			}
			if !matched {
				resolved[path] = append(resolved[path], call)
			}
			for _, address := range urls {
				call.URL = address
				resolved[path] = append(resolved[path], call)
			}
		}
	}
	return resolved
}

func (g SpringHTTPGroup) matches(owner string) bool {
	if slices.Contains(g.Types, owner) {
		return true
	}
	for _, pkg := range g.Packages {
		if strings.HasPrefix(owner, pkg+".") {
			return true
		}
	}
	return false
}
