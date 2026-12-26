// Package analyzer extracts symbols and references from language-specific ASTs.
package analyzer

import "github.com/seachicken/inga/go/internal/ast"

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

// Java extracts named methods and resolved method/constructor calls.
// Calls lacking a qualified target require separate symbol resolution.
func Java(root *ast.Node) Analysis {
	var result Analysis
	var visit func(*ast.Node, string)
	visit = func(node *ast.Node, caller string) {
		if node == nil {
			return
		}
		if node.Type == "METHOD" && node.QualifiedName != "" && node.End >= node.Start {
			caller = node.QualifiedName
			result.Symbols = append(result.Symbols, Symbol{
				ID: caller, Name: node.Name, Start: node.Start,
				End: node.End, Position: node.Position,
			})
		}

		if caller != "" && node.End >= node.Start {
			target := javaCallTarget(node)
			if target != "" {
				result.References = append(result.References, Reference{
					Caller: caller, Target: target, Position: node.Position,
				})
			}
		}

		for _, child := range node.Children {
			visit(child, caller)
		}
	}
	visit(root, "")
	return result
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
