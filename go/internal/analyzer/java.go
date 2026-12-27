package analyzer

import (
	"maps"
	"strings"

	"github.com/seachicken/inga/go/internal/ast"
)

type JavaAnalysis struct {
	Analysis
	Classes          []JavaClass
	Calls            []JavaCall
	MemberReferences []JavaMemberReference
	DeclaredMethods  []string
}

// Java extracts methods, fields and resolved references from the parser AST.
func Java(root *ast.Node) JavaAnalysis {
	var result JavaAnalysis
	var packageName string
	imports := make(map[string]string)
	var visit func(*ast.Node, *ast.Node, string, string, map[string][]string, map[string]string)
	visit = func(node, parent *ast.Node, owner, caller string, methods map[string][]string, variables map[string]string) {
		if node == nil {
			return
		}
		if node.Type == "COMPILATION_UNIT" {
			for _, child := range node.Children {
				if child != nil && child.Type == "PACKAGE" {
					owner = child.PackageName
					packageName = owner
				}
				if child != nil && child.Type == "IMPORT" && child.QualifiedName != "" {
					name := child.QualifiedName[strings.LastIndex(child.QualifiedName, ".")+1:]
					imports[name] = child.QualifiedName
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
			variables = make(map[string]string)
			for _, child := range node.Children {
				if child != nil && child.Type == "VARIABLE" {
					variables[child.Name] = javaQualifiedType(child.QualifiedName, packageName, imports)
				}
			}
			class := JavaClass{ID: owner, Parent: javaSuperclass(node, packageName, imports)}
			for _, name := range node.Interfaces {
				name, _, _ = strings.Cut(name, "<")
				class.Interfaces = append(class.Interfaces, javaQualifiedType(strings.TrimSpace(name), packageName, imports))
			}
			for _, child := range node.Children {
				if child != nil && child.Type == "METHOD" && child.QualifiedName != "" && child.End >= child.Start {
					methods[child.Name] = append(methods[child.Name], child.QualifiedName)
					result.DeclaredMethods = append(result.DeclaredMethods, child.QualifiedName)
					if child.Name != node.Name && javaVirtualMethod(child) {
						class.Methods = append(class.Methods, child.QualifiedName)
					}
				}
			}
			if node.Name != "" {
				result.Classes = append(result.Classes, class)
			}
		}
		if node.Type == "METHOD" || node.Type == "BLOCK" || node.Type == "LAMBDA_EXPRESSION" {
			variables = maps.Clone(variables)
		}
		if node.Type == "VARIABLE" && variables != nil {
			variables[node.Name] = javaQualifiedType(node.QualifiedName, packageName, imports)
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
						targets = javaOverloads(methods[selector.Name], javaTypedArguments(node.Children[1:], variables))
						if len(targets) == 0 && owner != "" {
							result.Calls = append(result.Calls, JavaCall{Owner: owner, Caller: caller, Name: selector.Name, Arguments: javaTypedArguments(node.Children[1:], variables), Position: node.Position})
						}
					}
				}
				if node.Type == "METHOD_INVOCATION" && len(node.Children) > 0 {
					selector := node.Children[0]
					if selector != nil && selector.Type == "MEMBER_SELECT" {
						receiverType := javaReceiverType(selector, owner, packageName, imports, variables)
						if receiverType == "" && target != "" {
							name, _, _ := strings.Cut(target, "-")
							receiverType = javaQualifiedType(strings.TrimSuffix(name, "."+selector.Name), packageName, imports)
						}
						if receiverType != "" && (target == "" || !strings.HasPrefix(target, receiverType+".") || (len(node.Children) > 1 && !strings.Contains(target, "-"))) {
							result.Calls = append(result.Calls, JavaCall{Owner: receiverType, Caller: caller, Name: selector.Name, Arguments: javaTypedArguments(node.Children[1:], variables), Position: node.Position})
						}
					}
				}
				if node.Type == "MEMBER_REFERENCE" {
					receiver := javaReceiverType(node, owner, packageName, imports, variables)
					if receiver != "" {
						result.MemberReferences = append(result.MemberReferences, JavaMemberReference{Owner: receiver, Caller: caller, Name: node.Name[strings.LastIndex(node.Name, ".")+1:], Target: target, Position: node.Position})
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
			visit(child, node, owner, caller, methods, variables)
		}
	}
	visit(root, nil, "", "", nil, nil)
	attachSpringRoutes(root, result.Symbols)
	result.HTTPCalls = springClientCalls(root, result.Symbols)
	return result
}

// The Java parser may emit short receiver types when project dependencies are absent.
func javaQualifiedType(name, packageName string, imports map[string]string) string {
	switch name {
	case "BOOLEAN", "BYTE", "SHORT", "INT", "LONG", "CHAR", "FLOAT", "DOUBLE", "VOID":
		return name
	}
	if name == "" || strings.Contains(name, ".") || strings.ContainsAny(name, "<>[]") {
		return name
	}
	if imported := imports[name]; imported != "" {
		return imported
	}
	if packageName != "" {
		return packageName + "." + name
	}
	return name
}

// Resolve the receiver even when javac could not load the referenced class.
func javaReceiverType(selector *ast.Node, owner, packageName string, imports, variables map[string]string) string {
	if len(selector.Children) == 0 || selector.Children[0] == nil {
		return ""
	}
	receiver := selector.Children[0]
	switch receiver.Type {
	case "IDENTIFIER":
		if receiver.Name == "this" {
			return owner
		}
		if name := variables[receiver.Name]; name != "" {
			return name
		}
		if selector.Type == "MEMBER_REFERENCE" {
			return javaQualifiedType(receiver.Name, packageName, imports)
		}
	case "NEW_CLASS":
		return javaQualifiedType(receiver.Name, packageName, imports)
	case "MEMBER_SELECT":
		if selector.Type == "MEMBER_REFERENCE" {
			return javaQualifiedType(javaTypeName(receiver), packageName, imports)
		}
	}
	return ""
}

// Keep local variable types available when selecting overloads across files.
func javaTypedArguments(arguments []*ast.Node, variables map[string]string) []*ast.Node {
	result := append([]*ast.Node(nil), arguments...)
	for i, argument := range result {
		if argument != nil && argument.Type == "IDENTIFIER" && variables[argument.Name] != "" {
			value := *argument
			value.QualifiedName = variables[argument.Name]
			result[i] = &value
		}
	}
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
	case "IDENTIFIER":
		return argument.QualifiedName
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

type JavaClass struct {
	ID         string
	Parent     string
	Methods    []string
	Interfaces []string
}

type JavaCall struct {
	Owner     string
	Caller    string
	Name      string
	Arguments []*ast.Node
	Position  int
}

type JavaMemberReference struct {
	Owner, Caller, Name, Target string
	Position                    int
}

func javaSuperclass(node *ast.Node, packageName string, imports map[string]string) string {
	if node.Type != "CLASS" {
		return ""
	}
	for _, child := range node.Children {
		if child == nil {
			continue
		}
		switch child.Type {
		case "MODIFIERS", "TYPE_PARAMETER":
			continue
		case "IDENTIFIER", "MEMBER_SELECT", "PARAMETERIZED_TYPE":
			name := javaTypeName(child)
			if name == "" || strings.Contains(name, ".") {
				return name
			}
			if imported := imports[name]; imported != "" {
				return imported
			}
			if packageName != "" {
				return packageName + "." + name
			}
			return name
		default:
			return ""
		}
	}
	return ""
}

func javaTypeName(node *ast.Node) string {
	if node.QualifiedName != "" {
		return node.QualifiedName
	}
	switch node.Type {
	case "PARAMETERIZED_TYPE":
		if len(node.Children) > 0 && node.Children[0] != nil {
			return javaTypeName(node.Children[0])
		}
	case "MEMBER_SELECT":
		if len(node.Children) > 0 && node.Children[0] != nil {
			return javaTypeName(node.Children[0]) + "." + node.Name
		}
	}
	return node.Name
}

func javaVirtualMethod(node *ast.Node) bool {
	for _, child := range node.Children {
		if child != nil && child.Type == "MODIFIERS" {
			for _, modifier := range strings.FieldsFunc(child.Name, func(r rune) bool { return r == ',' || r == ' ' || r == '|' }) {
				if modifier == "STATIC" || modifier == "PRIVATE" {
					return false
				}
			}
		}
	}
	return true
}

// JavaHierarchy resolves inherited calls and conservative virtual dispatch
// between project classes, after all source files have been indexed.
func JavaHierarchy(analyses map[string]JavaAnalysis) []Reference {
	classes := make(map[string]JavaClass)
	for _, analysis := range analyses {
		for _, class := range analysis.Classes {
			classes[class.ID] = class
		}
	}
	// Walk the full superclass/interface graph once per receiver, preserving
	// ancestry order and guarding against incomplete or cyclic declarations.
	ancestors := func(owner string) []JavaClass {
		seen := make(map[string]bool)
		var result []JavaClass
		queue := []string{owner}
		for len(queue) != 0 {
			id := queue[0]
			queue = queue[1:]
			if seen[id] || classes[id].ID == "" {
				continue
			}
			seen[id] = true
			class := classes[id]
			result = append(result, class)
			queue = append(queue, class.Parent)
			queue = append(queue, class.Interfaces...)
		}
		return result
	}
	declared := make(map[string]bool)
	methodsByOwner := make(map[string][]string)
	for _, analysis := range analyses {
		for _, method := range analysis.DeclaredMethods {
			declared[method] = true
			name, _, _ := strings.Cut(method, "-")
			if i := strings.LastIndex(name, "."); i >= 0 {
				owner := name[:i]
				methodsByOwner[owner] = append(methodsByOwner[owner], method)
			}
		}
	}
	var references []Reference
	for _, analysis := range analyses {
		for _, reference := range analysis.MemberReferences {
			if declared[reference.Target] {
				continue
			}
			for _, class := range ancestors(reference.Owner) {
				for _, method := range methodsByOwner[class.ID] {
					name, _, _ := strings.Cut(strings.TrimPrefix(method, class.ID+"."), "-")
					if name == reference.Name {
						references = append(references, Reference{Caller: reference.Caller, Target: method, Position: reference.Position})
					}
				}
			}
		}
	}
	for _, class := range classes {
		parents := ancestors(class.ID)[1:]
		for _, method := range class.Methods {
			signature := strings.TrimPrefix(method, class.ID+".")
			for _, parent := range parents {
				for _, inherited := range parent.Methods {
					if strings.TrimPrefix(inherited, parent.ID+".") == signature {
						references = append(references, Reference{Caller: inherited, Target: method})
					}
				}
			}
		}
	}
	for _, analysis := range analyses {
		for _, call := range analysis.Calls {
			for _, parent := range ancestors(call.Owner) {
				var candidates []string
				for _, method := range parent.Methods {
					name := strings.SplitN(strings.TrimPrefix(method, parent.ID+"."), "-", 2)[0]
					if name == call.Name {
						candidates = append(candidates, method)
					}
				}
				for _, target := range javaOverloads(candidates, call.Arguments) {
					references = append(references, Reference{Caller: call.Caller, Target: target, Position: call.Position})
				}
				if len(candidates) > 0 {
					break
				}
			}
		}
	}
	return references
}
