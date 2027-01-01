package analyzer

import (
	"maps"
	"strconv"
	"strings"
	"unicode"
	"unicode/utf16"
	"unicode/utf8"

	"github.com/seachicken/inga/go/internal/ast"
)

type KotlinAnalysis struct {
	Analysis
	Classes          []KotlinClass
	Calls            []KotlinCall
	PropertyAccesses []KotlinPropertyAccess
	ReturnTypes      map[string]string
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
	Chain     []string
}

type KotlinPropertyAccess struct {
	Owner, Caller, Name, Fallback string
	Position                      int
}

// Kotlin extracts declarations and references from the Kotlin parser.
func Kotlin(root *ast.Node) KotlinAnalysis {
	return KotlinWithSource(root, "")
}

// KotlinWithSource uses the source prefix to distinguish primary constructor
// properties (val/var) from ordinary parameters; the parser omits those tokens.
func KotlinWithSource(root *ast.Node, content string) KotlinAnalysis {
	var result KotlinAnalysis
	result.ReturnTypes = make(map[string]string)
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
	properties := make(map[string]bool)
	propertyNodes := make(map[*ast.Node]string)
	propertyTypes := make(map[string]string)
	functionIDs := make(map[*ast.Node]string)
	anonymousOwners := make(map[*ast.Node]string)
	anonymousCallers := make(map[string]string)
	enclosingOwners := make(map[string]string)
	units := utf16.Encode([]rune(content))
	var collect func(*ast.Node, string, string, bool)
	collect = func(node *ast.Node, owner, scope string, constructor bool) {
		if node == nil {
			return
		}
		if node.Type == "CLASS" || node.Type == "OBJECT_DECLARATION" {
			constructor = false
		}
		if node.Type == "OBJECT_DECLARATION" && node.Name == "" && !kotlinHasModifier(node, "companion") {
			anonymousOwner := kotlinQualifiedName(scope, "<object@"+strconv.Itoa(node.TextOffset)+">")
			anonymousOwners[node] = anonymousOwner
			if methods[scope] || properties[scope] {
				anonymousCallers[anonymousOwner] = scope
			}
			enclosingOwners[anonymousOwner] = owner
			owner, scope = anonymousOwner, anonymousOwner
		}
		if (node.Type == "CLASS" || node.Type == "OBJECT_DECLARATION") && (node.Name != "" || kotlinHasModifier(node, "companion")) {
			name := node.Name
			if name == "" {
				name = "Companion"
			}
			owner = kotlinQualifiedName(owner, name)
			scope = owner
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
			if node.Type == "CLASS" && node.TextRange != nil && !kotlinHasModifier(node, "abstract") {
				// Constructor declarations cover the class header rather than its member bodies.
				end := node.TextRange.End
				arity := 0
				for _, child := range node.Children {
					if child == nil {
						continue
					}
					if child.Type == "CLASS_BODY" && child.TextRange != nil {
						end = child.TextRange.Start
					}
					if child.Type == "PRIMARY_CONSTRUCTOR" {
						arity = kotlinArity(child, "VALUE_PARAMETER_LIST", "VALUE_PARAMETER")
					}
				}
				// The PSI uses CLASS for interfaces too. Only source-backed class declarations are eligible.
				if node.TextRange.Start >= 0 && node.TextOffset <= len(units) && node.TextRange.Start < node.TextOffset {
					header := strings.Fields(string(utf16.Decode(units[node.TextRange.Start:node.TextOffset])))
					if len(header) > 0 && header[len(header)-1] == "class" {
						result.Symbols = append(result.Symbols, Symbol{ID: kotlinFunctionID(owner, arity), Name: node.Name, Start: node.TextRange.Start, End: end, Position: node.TextOffset})
					}
				}
			}
			result.Classes = append(result.Classes, class)
		}
		if node.Type == "FUN" && node.TextRange != nil {
			qualifiedName := node.QualifiedName
			// The Kotlin parser omits qualified names for methods of object literals.
			_, isAnonymousOwner := enclosingOwners[owner]
			if qualifiedName == "" && node.Name != "" && scope == owner && isAnonymousOwner {
				qualifiedName = kotlinQualifiedName(owner, node.Name)
			}
			if qualifiedName != "" {
				id := kotlinFunctionID(qualifiedName, kotlinArity(node, "VALUE_PARAMETER_LIST", "VALUE_PARAMETER"))
				functionIDs[node] = id
				methods[id] = true
				for _, child := range node.Children {
					if child != nil && child.Type == "TYPE_REFERENCE" {
						result.ReturnTypes[id] = qualify(kotlinTypeName(child))
						break
					}
				}
				if enclosing := anonymousCallers[owner]; enclosing != "" && scope == owner {
					result.References = append(result.References, Reference{Caller: enclosing, Target: id, Position: node.TextOffset})
				}
				scope = id
				result.Symbols = append(result.Symbols, Symbol{ID: id, Name: node.Name, Start: node.TextRange.Start, End: node.TextRange.End, Position: node.TextOffset})
			}
		}
		if node.Type == "PRIMARY_CONSTRUCTOR" {
			constructor = true
		}
		name := ""
		if node.Type == "PROPERTY" && node.QualifiedName != "" {
			name = node.QualifiedName
		}
		if constructor && node.Type == "VALUE_PARAMETER" && kotlinConstructorProperty(node, units) {
			name = kotlinQualifiedName(owner, node.Name)
		}
		if name != "" && node.TextRange != nil {
			id := kotlinPropertyID(name)
			properties[id] = true
			propertyNodes[node] = id
			scope = id
			propertyTypes[id] = qualify(kotlinVariableType(node))
			result.Symbols = append(result.Symbols, Symbol{ID: id, Name: node.Name, Start: node.TextRange.Start, End: node.TextRange.End, Position: node.TextOffset, Field: true})
		}
		for _, child := range node.Children {
			collect(child, owner, scope, constructor && (node.Type == "PRIMARY_CONSTRUCTOR" || node.Type == "VALUE_PARAMETER_LIST"))
		}
	}
	collect(root, root.PackageName, root.PackageName, false)

	var receiverType func(*ast.Node, string, map[string]string) string
	receiverType = func(node *ast.Node, owner string, variables map[string]string) string {
		if node == nil {
			return ""
		}
		switch node.Type {
		case "REFERENCE_EXPRESSION":
			if local, ok := variables[node.Name]; ok {
				return local
			}
			return propertyTypes[kotlinPropertyID(kotlinQualifiedName(owner, node.Name))]
		case "THIS_EXPRESSION":
			return owner
		case "CALL_EXPRESSION":
			return qualify(kotlinCallName(node))
		case "DOT_QUALIFIED_EXPRESSION", "SAFE_ACCESS_EXPRESSION":
			if len(node.Children) >= 2 {
				last := node.Children[len(node.Children)-1]
				if last != nil && last.Type == "REFERENCE_EXPRESSION" {
					return propertyTypes[kotlinPropertyID(kotlinQualifiedName(receiverType(node.Children[0], owner, variables), last.Name))]
				}
			}
		}
		return ""
	}
	addPropertyAccess := func(owner, caller, name, fallback string, pos int) {
		if name == "" {
			return
		}
		if owner != "" && properties[kotlinPropertyID(kotlinQualifiedName(owner, name))] {
			result.References = append(result.References, Reference{Caller: caller, Target: kotlinPropertyID(kotlinQualifiedName(owner, name)), Position: pos})
			return
		}
		if owner == "" && fallback != "" && properties[kotlinPropertyID(fallback)] {
			result.References = append(result.References, Reference{Caller: caller, Target: kotlinPropertyID(fallback), Position: pos})
			return
		}
		result.PropertyAccesses = append(result.PropertyAccesses, KotlinPropertyAccess{Owner: owner, Caller: caller, Name: name, Fallback: fallback, Position: pos})
	}
	var visit func(*ast.Node, *ast.Node, string, string, map[string]string)
	visit = func(node, parent *ast.Node, caller, owner string, variables map[string]string) {
		if node == nil {
			return
		}
		if id := propertyNodes[node]; id != "" {
			caller = id
			name := strings.TrimSuffix(id, "#property")
			owner = strings.TrimSuffix(name, "."+node.Name)
			if owner == root.PackageName {
				owner = ""
			}
			variables = make(map[string]string)
		}
		if anonymousOwner := anonymousOwners[node]; anonymousOwner != "" {
			owner = anonymousOwner
		}
		if node.Type == "FUN" {
			if id := functionIDs[node]; id != "" {
				caller = id
				if node.QualifiedName != "" {
					owner = strings.TrimSuffix(node.QualifiedName, "."+node.Name)
					if owner == node.QualifiedName || owner == root.PackageName {
						owner = ""
					}
					variables = make(map[string]string)
				} else {
					// Object methods can capture locals and access their enclosing class.
					variables = maps.Clone(variables)
					if variables == nil {
						variables = make(map[string]string)
					}
				}
			} else {
				variables = maps.Clone(variables)
			}
		}
		if node.Type == "BLOCK" {
			variables = maps.Clone(variables)
		}
		if caller != "" {
			if (node.Type == "VALUE_PARAMETER" || node.Type == "PROPERTY") && propertyNodes[node] == "" {
				if name := kotlinVariableType(node); name != "" {
					variables[node.Name] = qualify(name)
				} else {
					variables[node.Name] = ""
				}
			}
			if (node.Type == "DOT_QUALIFIED_EXPRESSION" || node.Type == "SAFE_ACCESS_EXPRESSION") && len(node.Children) >= 2 {
				last := node.Children[len(node.Children)-1]
				if last != nil && last.Type == "REFERENCE_EXPRESSION" {
					if typ := receiverType(node.Children[0], owner, variables); typ != "" {
						addPropertyAccess(typ, caller, last.Name, "", last.TextOffset)
					}
				}
			}
			if node.Type == "REFERENCE_EXPRESSION" && kotlinPropertyIdentifier(node, parent) {
				if _, local := variables[node.Name]; !local {
					addPropertyAccess(owner, caller, node.Name, qualify(node.Name), node.TextOffset)
				}
			}
			if node.Type == "CALL_EXPRESSION" {
				name := kotlinCallName(node)
				arity := kotlinCallArity(node)
				if name != "" {
					var target, receiverType string
					super := false
					if parent != nil && (parent.Type == "DOT_QUALIFIED_EXPRESSION" || parent.Type == "SAFE_ACCESS_EXPRESSION") && len(parent.Children) >= 2 && parent.Children[len(parent.Children)-1] == node {
						super = parent.Children[0] != nil && parent.Children[0].Type == "SUPER_EXPRESSION"
						var chain []string
						receiverType, chain = kotlinCallReceiver(parent.Children[0], owner, variables, qualify, propertyTypes)
						if receiverType != "" && len(chain) > 0 {
							result.Calls = append(result.Calls, KotlinCall{Owner: receiverType, Caller: caller, Signature: kotlinFunctionID(name, arity), Position: node.TextOffset, Chain: chain})
							receiverType = ""
						}

						if receiverType == "" && kotlinLooksLikeType(name) {
							if prefix := kotlinQualifiedExpressionName(parent.Children[0]); prefix != "" {
								target = kotlinFunctionID(prefix+"."+name, arity)
							}
						}
						if receiverType != "" && !super {
							target = kotlinFunctionID(kotlinQualifiedName(receiverType, name), arity)
						}
					} else {
						receiverType = owner
						for current := owner; current != ""; current = enclosingOwners[current] {
							member := kotlinFunctionID(kotlinQualifiedName(current, name), arity)
							if methods[member] {
								target = member
								receiverType = current
								break
							}
						}
						if target == "" {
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
	analyzeJVMHTTP(root, &result.Analysis)
	return result
}

func kotlinPropertyID(name string) string { return name + "#property" }

func kotlinConstructorProperty(node *ast.Node, units []uint16) bool {
	if node.TextRange == nil || node.TextRange.Start < 0 || node.TextOffset < node.TextRange.Start || node.TextOffset > len(units) {
		return false
	}
	for _, token := range strings.Fields(string(utf16.Decode(units[node.TextRange.Start:node.TextOffset]))) {
		if token == "val" || token == "var" {
			return true
		}
	}
	return false
}

func kotlinPropertyIdentifier(node, parent *ast.Node) bool {
	if parent == nil || node.Name == "" || node.Name == "this" || node.Name == "super" {
		return false
	}
	switch parent.Type {
	case "USER_TYPE", "TYPE_REFERENCE", "THIS_EXPRESSION", "SUPER_EXPRESSION", "VALUE_ARGUMENT_NAME", "IMPORT_DIRECTIVE", "PACKAGE_DIRECTIVE":
		return false
	case "CALL_EXPRESSION":
		return len(parent.Children) == 0 || parent.Children[0] != node
	case "DOT_QUALIFIED_EXPRESSION", "SAFE_ACCESS_EXPRESSION":
		return len(parent.Children) == 0 || parent.Children[len(parent.Children)-1] != node
	}
	return true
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

func kotlinCallArity(node *ast.Node) int {
	arity := kotlinArity(node, "VALUE_ARGUMENT_LIST", "VALUE_ARGUMENT")
	for _, child := range node.Children {
		if child != nil && child.Type == "LAMBDA_ARGUMENT" {
			arity++
		}
	}
	return arity
}

func kotlinLooksLikeType(name string) bool {
	r, _ := utf8.DecodeRuneInString(name)
	return unicode.IsUpper(r)
}

// A chain records calls whose result type must be resolved from other files.
func kotlinCallReceiver(node *ast.Node, owner string, variables map[string]string, qualify func(string) string, properties map[string]string) (string, []string) {
	if node == nil {
		return "", nil
	}
	switch node.Type {
	case "REFERENCE_EXPRESSION":
		if typ, local := variables[node.Name]; local {
			return typ, nil
		}
		if typ := properties[kotlinPropertyID(kotlinQualifiedName(owner, node.Name))]; typ != "" {
			return typ, nil
		}
		if kotlinLooksLikeType(node.Name) {
			return qualify(node.Name), nil
		}
	case "THIS_EXPRESSION":
		return owner, nil
	case "SUPER_EXPRESSION":
		return owner, nil
	case "CALL_EXPRESSION":
		if name := kotlinCallName(node); kotlinLooksLikeType(name) {
			return qualify(name), nil
		}
	case "DOT_QUALIFIED_EXPRESSION", "SAFE_ACCESS_EXPRESSION":
		if len(node.Children) < 2 {
			break
		}
		receiver, last := node.Children[0], node.Children[len(node.Children)-1]
		if last == nil {
			break
		}
		typ, chain := kotlinCallReceiver(receiver, owner, variables, qualify, properties)
		if last.Type == "CALL_EXPRESSION" {
			name := kotlinCallName(last)
			if typ != "" {
				return typ, append(chain, kotlinFunctionID(name, kotlinCallArity(last)))
			}
			if kotlinLooksLikeType(name) {
				if prefix := kotlinQualifiedExpressionName(receiver); prefix != "" {
					return prefix + "." + name, nil
				}
			}
		}
		if last.Type == "REFERENCE_EXPRESSION" && typ != "" && len(chain) == 0 {
			return properties[kotlinPropertyID(kotlinQualifiedName(typ, last.Name))], nil
		}
	}
	return "", nil
}

func kotlinQualifiedExpressionName(node *ast.Node) string {
	if node == nil {
		return ""
	}
	if node.Type == "REFERENCE_EXPRESSION" {
		return node.Name
	}
	if node.Type == "DOT_QUALIFIED_EXPRESSION" && len(node.Children) == 2 {
		left, right := kotlinQualifiedExpressionName(node.Children[0]), kotlinQualifiedExpressionName(node.Children[1])
		if left != "" && right != "" {
			return left + "." + right
		}
	}
	return ""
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
	returns := make(map[string]string)
	for _, analysis := range analyses {
		maps.Copy(returns, analysis.ReturnTypes)
	}
	for _, analysis := range analyses {
		for _, class := range analysis.Classes {
			classes[class.ID] = class
		}
	}
	var references []Reference
	ancestry := make(map[string][]KotlinClass)
	ancestors := func(class KotlinClass) []KotlinClass {
		if result, ok := ancestry[class.ID]; ok {
			return result
		}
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
		ancestry[class.ID] = result
		return result
	}
	properties := make(map[string]bool)
	for _, analysis := range analyses {
		for _, symbol := range analysis.Symbols {
			if symbol.Field {
				properties[symbol.ID] = true
			}
		}
	}
	for _, analysis := range analyses {
		for _, access := range analysis.PropertyAccesses {
			var candidates []string
			if access.Owner != "" {
				candidates = append(candidates, kotlinPropertyID(kotlinQualifiedName(access.Owner, access.Name)))
				for _, parent := range ancestors(classes[access.Owner]) {
					candidates = append(candidates, kotlinPropertyID(kotlinQualifiedName(parent.ID, access.Name)))
				}
			}
			if access.Fallback != "" {
				candidates = append(candidates, kotlinPropertyID(access.Fallback))
			}
			for _, id := range candidates {
				if properties[id] {
					references = append(references, Reference{Caller: access.Caller, Target: id, Position: access.Position})
					break
				}
			}
		}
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
			owner := call.Owner
			for _, signature := range call.Chain {
				owner = returns[kotlinQualifiedName(owner, signature)]
				if owner == "" {
					break
				}
			}
			class, exists := classes[owner]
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
					if len(call.Chain) > 0 {
						references = append(references, Reference{Caller: call.Caller, Target: kotlinQualifiedName(owner, call.Signature), Position: call.Position})
					}
					continue
				}
			}
			if companion, ok := classes[owner+".Companion"]; ok && !call.Super {
				for _, method := range companion.Methods {
					if method == call.Signature {
						references = append(references, Reference{Caller: call.Caller, Target: kotlinQualifiedName(companion.ID, method), Position: call.Position})
					}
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
