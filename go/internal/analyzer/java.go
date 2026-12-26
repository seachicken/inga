// Package analyzer extracts symbols and references from language-specific ASTs.
package analyzer

import (
	"strings"

	"github.com/seachicken/inga/go/internal/ast"
)

type Symbol struct {
	ID       string
	Name     string
	Start    int
	End      int
	Position int
}

type Reference struct {
	Caller   string
	Target   string
	Position int
}

type Analysis struct {
	Symbols    []Symbol
	References []Reference
}

// Java extracts methods, fields and resolved references from the parser AST.
func Java(root *ast.Node) Analysis {
	var result Analysis
	var visit func(*ast.Node, *ast.Node, string, string, map[string][]string)
	visit = func(node, parent *ast.Node, owner, caller string, methods map[string][]string) {
		if node == nil {
			return
		}
		if node.Type == "COMPILATION_UNIT" {
			for _, child := range node.Children {
				if child != nil && child.Type == "PACKAGE" {
					owner = child.PackageName
				}
			}
		}
		if javaClass(node) {
			if owner != "" {
				owner += "."
			}
			owner += node.Name
			caller = ""
			methods = make(map[string][]string)
			for _, child := range node.Children {
				if child != nil && child.Type == "METHOD" && child.QualifiedName != "" && child.End >= child.Start {
					methods[child.Name] = append(methods[child.Name], child.QualifiedName)
				}
			}
		}
		if node.End >= node.Start {
			if node.Type == "METHOD" && node.QualifiedName != "" {
				caller = node.QualifiedName
				result.Symbols = append(result.Symbols, javaSymbol(node, caller))
			} else if node.Type == "VARIABLE" && javaClass(parent) && owner != "" {
				caller = owner + "." + node.Name
				result.Symbols = append(result.Symbols, javaSymbol(node, caller))
			}
			if caller != "" {
				target := javaCallTarget(node)
				if target == "" && node.Type == "MEMBER_SELECT" &&
					(parent == nil || parent.Type != "METHOD_INVOCATION" || javaCallTarget(parent) != node.QualifiedName) {
					target = node.QualifiedName
				}
				var targets []string
				if target != "" {
					targets = []string{target}
				} else if node.Type == "METHOD_INVOCATION" && len(node.Children) > 0 {
					selector := node.Children[0]
					if selector != nil && selector.Type == "IDENTIFIER" && selector.Name != "this" && selector.Name != "super" {
						targets = javaOverloads(methods[selector.Name], node.Children[1:])
					}
				}
				for _, target := range targets {
					result.References = append(result.References, Reference{
						Caller: caller, Target: target, Position: node.Position,
					})
				}
			}
		}

		for _, child := range node.Children {
			visit(child, node, owner, caller, methods)
		}
	}
	visit(root, nil, "", "", nil)
	return result
}

func javaClass(node *ast.Node) bool {
	if node == nil {
		return false
	}
	switch node.Type {
	case "CLASS", "INTERFACE", "ENUM", "RECORD", "ANNOTATION_TYPE":
		return true
	}
	return false
}

func javaSymbol(node *ast.Node, id string) Symbol {
	return Symbol{ID: id, Name: node.Name, Start: node.Start, End: node.End, Position: node.Position}
}

func javaCallTarget(node *ast.Node) string {
	switch node.Type {
	case "NEW_CLASS", "MEMBER_REFERENCE":
		return node.QualifiedName
	case "METHOD_INVOCATION":
		for _, child := range node.Children {
			if child != nil && (child.Type == "MEMBER_SELECT" || child.Type == "IDENTIFIER") {
				return child.QualifiedName
			}
		}
	}
	return ""
}

// javaOverloads prefers exact argument types, preserving possible targets when
// the available AST cannot distinguish overloads or implicit conversions.
func javaOverloads(candidates []string, arguments []*ast.Node) []string {
	var matchingArity, exact []string
	for _, candidate := range candidates {
		parts := strings.Split(candidate, "-")
		parameters := parts[1:]
		if len(parameters) != len(arguments) {
			continue
		}
		matchingArity = append(matchingArity, candidate)
		matches := true
		for i, argument := range arguments {
			if javaArgumentType(argument) != parameters[i] {
				matches = false
				break
			}
		}
		if matches {
			exact = append(exact, candidate)
		}
	}
	if len(exact) > 0 {
		return exact
	}
	if len(matchingArity) > 0 {
		return matchingArity
	}
	return candidates
}

func javaArgumentType(argument *ast.Node) string {
	if argument == nil {
		return ""
	}
	switch argument.Type {
	case "STRING_LITERAL":
		return "java.lang.String"
	case "INT_LITERAL", "LONG_LITERAL", "FLOAT_LITERAL", "DOUBLE_LITERAL", "BOOLEAN_LITERAL", "CHAR_LITERAL":
		return strings.TrimSuffix(argument.Type, "_LITERAL")
	case "PARENTHESIZED":
		if len(argument.Children) == 1 {
			return javaArgumentType(argument.Children[0])
		}
	}
	return ""
}
