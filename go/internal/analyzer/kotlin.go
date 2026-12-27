package analyzer

import (
	"maps"
	"strconv"
	"strings"

	"github.com/seachicken/inga/go/internal/ast"
)

type KotlinAnalysis struct {
	Analysis
	Classes []KotlinClass
	Calls   []KotlinCall
}

type KotlinClass struct {
	ID        string
	Parents   []string
	Methods   []string
	Overrides []string
}

type KotlinCall struct {
	Owner     string
	Caller    string
	Signature string
	Position  int
	Super     bool
}

// Kotlin extracts function declarations and basic calls from the Kotlin parser.
func Kotlin(root *ast.Node) KotlinAnalysis {
	var result KotlinAnalysis
	if root == nil {
		return result
	}
	imports := make(map[string]string)
	for _, child := range root.Children {
		if child == nil || child.Type != "IMPORT_LIST" {
			continue
		}
		for _, entry := range child.Children {
			if entry == nil || entry.Type != "IMPORT_DIRECTIVE" || entry.QualifiedName == "" {
				continue
			}
			name, alias, hasAlias := strings.Cut(entry.QualifiedName, " as ")
			if !hasAlias {
				alias = name[strings.LastIndex(name, ".")+1:]
			}
			if alias != "*" {
				imports[alias] = name
			}
		}
	}
	qualify := func(name string) string {
		if name == "" || strings.Contains(name, ".") {
			return name
		}
		if imported := imports[name]; imported != "" {
			return imported
		}
		return kotlinQualifiedName(root.PackageName, name)
	}
	methods := make(map[string]bool)
	var collect func(*ast.Node, string)
	collect = func(node *ast.Node, owner string) {
		if node == nil {
			return
		}
		if node.Type == "CLASS" && node.Name != "" {
			owner = kotlinQualifiedName(owner, node.Name)
			class := KotlinClass{ID: owner}
			for _, child := range node.Children {
				if child == nil {
					continue
				}
				switch child.Type {
				case "SUPER_TYPE_LIST":
					for _, entry := range child.Children {
						if entry == nil {
							continue
						}
						if name := kotlinSupertype(entry); name != "" {
							class.Parents = append(class.Parents, qualify(name))
						}
					}
				case "CLASS_BODY":
					for _, method := range child.Children {
						if method == nil || method.Type != "FUN" || method.QualifiedName == "" {
							continue
						}
						id := kotlinFunctionID(method.Name, kotlinArity(method, "VALUE_PARAMETER_LIST", "VALUE_PARAMETER"))
						class.Methods = append(class.Methods, id)
						if kotlinHasModifier(method, "override") {
							class.Overrides = append(class.Overrides, id)
						}
					}
				}
			}
			result.Classes = append(result.Classes, class)
		}
		if node.Type == "FUN" && node.QualifiedName != "" && node.TextRange != nil {
			id := kotlinFunctionID(node.QualifiedName, kotlinArity(node, "VALUE_PARAMETER_LIST", "VALUE_PARAMETER"))
			methods[id] = true
			result.Symbols = append(result.Symbols, Symbol{ID: id, Name: node.Name, Start: node.TextRange.Start, End: node.TextRange.End, Position: node.TextOffset})
		}
		for _, child := range node.Children {
			collect(child, owner)
		}
	}
	collect(root, root.PackageName)

	var visit func(*ast.Node, *ast.Node, string, string, map[string]string)
	visit = func(node, parent *ast.Node, caller, owner string, variables map[string]string) {
		if node == nil {
			return
		}
		if node.Type == "FUN" {
			if node.QualifiedName == "" {
				return
			}
			caller = kotlinFunctionID(node.QualifiedName, kotlinArity(node, "VALUE_PARAMETER_LIST", "VALUE_PARAMETER"))
			owner = strings.TrimSuffix(node.QualifiedName, "."+node.Name)
			if owner == node.QualifiedName || owner == root.PackageName {
				owner = ""
			}
			variables = make(map[string]string)
		}
		if node.Type == "BLOCK" {
			variables = maps.Clone(variables)
		}
		if caller != "" {
			if node.Type == "VALUE_PARAMETER" || node.Type == "PROPERTY" {
				if name := kotlinVariableType(node); name != "" {
					variables[node.Name] = qualify(name)
				} else {
					delete(variables, node.Name)
				}
			}
			if node.Type == "CALL_EXPRESSION" {
				name := kotlinCallName(node)
				arity := kotlinArity(node, "VALUE_ARGUMENT_LIST", "VALUE_ARGUMENT")
				if name != "" {
					var target, receiverType string
					super := false
					if parent != nil && (parent.Type == "DOT_QUALIFIED_EXPRESSION" || parent.Type == "SAFE_ACCESS_EXPRESSION") && len(parent.Children) >= 2 && parent.Children[len(parent.Children)-1] == node {
						receiver := parent.Children[0]
						if receiver != nil {
							switch receiver.Type {
							case "REFERENCE_EXPRESSION":
								receiverType = variables[receiver.Name]
							case "THIS_EXPRESSION":
								receiverType = owner
							case "CALL_EXPRESSION":
								receiverType = qualify(kotlinCallName(receiver))
							}
						}
						if receiverType != "" && !super {
							target = kotlinFunctionID(kotlinQualifiedName(receiverType, name), arity)
						}
					} else {
						receiverType = owner
						member := kotlinFunctionID(kotlinQualifiedName(owner, name), arity)
						if owner != "" && methods[member] {
							target = member
						} else {
							target = kotlinFunctionID(qualify(name), arity)
						}
					}
					if receiverType != "" {
						result.Calls = append(result.Calls, KotlinCall{Owner: receiverType, Caller: caller, Signature: kotlinFunctionID(name, arity), Position: node.TextOffset, Super: super})
					}
					if target != "" {
						result.References = append(result.References, Reference{Caller: caller, Target: target, Position: node.TextOffset})
					}
				}
			}
		}
		for _, child := range node.Children {
			visit(child, node, caller, owner, variables)
		}
	}
	visit(root, nil, "", "", nil)
	attachSpringRoutes(root, result.Symbols)
	result.HTTPCalls = springClientCalls(root, result.Symbols)
	return result
}

func kotlinQualifiedName(owner, name string) string {
	if owner == "" {
		return name
	}
	return owner + "." + name
}

func kotlinFunctionID(name string, arity int) string {
	if arity == 0 {
		return name
	}
	return name + "-" + strconv.Itoa(arity)
}

func kotlinArity(node *ast.Node, listType, itemType string) int {
	for _, child := range node.Children {
		if child == nil || child.Type != listType {
			continue
		}
		count := 0
		for _, item := range child.Children {
			if item != nil && item.Type == itemType {
				count++
			}
		}
		return count
	}
	return 0
}

func kotlinCallName(node *ast.Node) string {
	for _, child := range node.Children {
		if child != nil && child.Type == "REFERENCE_EXPRESSION" {
			return child.Name
		}
	}
	return ""
}

func kotlinVariableType(node *ast.Node) string {
	for _, child := range node.Children {
		if child == nil {
			continue
		}
		if child.Type == "TYPE_REFERENCE" {
			return kotlinTypeName(child)
		}
		if child.Type == "CALL_EXPRESSION" {
			return kotlinCallName(child)
		}
	}
	return ""
}

func kotlinTypeName(node *ast.Node) string {
	if node.Type == "REFERENCE_EXPRESSION" {
		return node.Name
	}
	var names []string
	for _, child := range node.Children {
		if child != nil && (child.Type == "USER_TYPE" || child.Type == "REFERENCE_EXPRESSION" || child.Type == "NULLABLE_TYPE") {
			if name := kotlinTypeName(child); name != "" {
				names = append(names, name)
			}
		}
	}
	return strings.Join(names, ".")
}

func kotlinSupertype(node *ast.Node) string {
	if node.Type == "TYPE_REFERENCE" {
		return kotlinTypeName(node)
	}
	for _, child := range node.Children {
		if child != nil && (child.Type == "TYPE_REFERENCE" || child.Type == "CONSTRUCTOR_CALLEE") {
			if name := kotlinSupertype(child); name != "" {
				return name
			}
		}
	}
	return ""
}

func kotlinHasModifier(node *ast.Node, modifier string) bool {
	for _, child := range node.Children {
		if child == nil || child.Type != "MODIFIER_LIST" {
			continue
		}
		for _, item := range child.Children {
			if item != nil && item.Type == modifier {
				return true
			}
		}
	}
	return false
}

// KotlinHierarchy resolves inherited calls and override relationships across files.
func KotlinHierarchy(analyses map[string]KotlinAnalysis) []Reference {
	classes := make(map[string]KotlinClass)
	for _, analysis := range analyses {
		for _, class := range analysis.Classes {
			classes[class.ID] = class
		}
	}
	var references []Reference
	ancestors := func(class KotlinClass) []KotlinClass {
		seen := map[string]bool{class.ID: true}
		queue := append([]string(nil), class.Parents...)
		var result []KotlinClass
		for len(queue) > 0 {
			id := queue[0]
			queue = queue[1:]
			if seen[id] {
				continue
			}
			seen[id] = true
			if parent, ok := classes[id]; ok {
				result = append(result, parent)
				queue = append(queue, parent.Parents...)
			}
		}
		return result
	}
	for _, class := range classes {
		for _, signature := range class.Overrides {
			for _, ancestor := range ancestors(class) {
				for _, method := range ancestor.Methods {
					if method == signature {
						references = append(references, Reference{Caller: kotlinQualifiedName(ancestor.ID, method), Target: kotlinQualifiedName(class.ID, signature)})
					}
				}
			}
		}
	}
	for _, analysis := range analyses {
		for _, call := range analysis.Calls {
			class, exists := classes[call.Owner]
			if !exists {
				continue
			}
			if !call.Super {
				local := false
				for _, method := range class.Methods {
					if method == call.Signature {
						local = true
						break
					}
				}
				if local {
					continue
				}
			}
			for _, ancestor := range ancestors(class) {
				for _, method := range ancestor.Methods {
					if method == call.Signature {
						references = append(references, Reference{Caller: call.Caller, Target: kotlinQualifiedName(ancestor.ID, method), Position: call.Position})
					}
				}
			}
		}
	}
	return references
}
