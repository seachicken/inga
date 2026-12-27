package analyzer

import (
	"maps"
	"net/url"
	"strings"

	"github.com/seachicken/inga/go/internal/ast"
)

const restTemplate = "org.springframework.web.client.RestTemplate"
const restOperations = "org.springframework.web.client.RestOperations"
const webClient = "org.springframework.web.reactive.function.client.WebClient"

// springClientCalls resolves literal requests from the parser's invocation trees.
func springClientCalls(root *ast.Node, symbols []Symbol) []HTTPCall {
	imports := make(map[string]string)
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
		}
		for _, child := range n.Children {
			scan(child)
		}
	}
	scan(root)
	qualify := func(name string) string {
		if value := imports[name]; value != "" {
			return value
		}
		return name
	}
	byPosition := make(map[int]string)
	for _, s := range symbols {
		byPosition[s.Position] = s.ID
	}
	var calls []HTTPCall
	var visit func(*ast.Node, string, map[string]string, map[string]string, map[string]string)
	visit = func(n *ast.Node, caller string, variables map[string]string, baseURLs map[string]string, uriValues map[string]string) {
		if n == nil {
			return
		}
		if javaClass(n) || n.Type == "OBJECT_DECLARATION" {
			caller = ""
			variables = make(map[string]string)
			baseURLs = make(map[string]string)
			uriValues = make(map[string]string)
			for _, child := range n.Children {
				if child != nil && child.Type == "VARIABLE" {
					variables[child.Name] = qualify(child.QualifiedName)
					uriValues[child.Name] = springVariableURI(child, uriValues, qualify)
				}
			}
			// Kotlin properties and primary constructor parameters are visible throughout the class.
			for _, child := range n.Children {
				if child == nil {
					continue
				}
				if child.Type == "CLASS_BODY" || child.Type == "PRIMARY_CONSTRUCTOR" {
					members := child.Children
					if child.Type == "PRIMARY_CONSTRUCTOR" && len(members) > 0 && members[0] != nil {
						members = members[0].Children
					}
					for _, member := range members {
						if member != nil && (member.Type == "PROPERTY" || member.Type == "VALUE_PARAMETER") {
							variables[member.Name] = kotlinSpringVariableType(member, qualify)
							baseURLs[member.Name] = springVariableBaseURL(member, qualify)
						}
					}
				}
			}
		}
		if n.Type == "METHOD" || n.Type == "FUN" {
			pos := n.Position
			if n.Type == "FUN" {
				pos = n.TextOffset
			}
			caller = byPosition[pos]
			variables = maps.Clone(variables)
			baseURLs = maps.Clone(baseURLs)
			uriValues = maps.Clone(uriValues)
		}
		if n.Type == "BLOCK" {
			variables = maps.Clone(variables)
			baseURLs = maps.Clone(baseURLs)
			uriValues = maps.Clone(uriValues)
		}
		if n.Type == "PROPERTY" || n.Type == "VALUE_PARAMETER" {
			variables[n.Name] = kotlinSpringVariableType(n, qualify)
		}
		if n.Type == "PROPERTY" || n.Type == "VALUE_PARAMETER" || n.Type == "VARIABLE" {
			baseURLs[n.Name] = springVariableBaseURL(n, qualify)
			if n.Type == "VARIABLE" {
				variables[n.Name] = qualify(n.QualifiedName)
			}
			uriValues[n.Name] = springVariableURI(n, uriValues, qualify)
		}
		if caller != "" {
			var route HTTPRoute
			if n.Type == "METHOD_INVOCATION" {
				route = javaSpringCall(n, qualify, baseURLs, variables, uriValues)
			}
			if n.Type == "DOT_QUALIFIED_EXPRESSION" || n.Type == "SAFE_ACCESS_EXPRESSION" {
				route = kotlinSpringCall(n, variables, qualify, baseURLs)
			}
			if route.Method != "" && route.Path != "" {
				pos := n.Position
				if n.TextRange != nil {
					pos = n.TextOffset
				}
				calls = append(calls, HTTPCall{Caller: caller, Route: HTTPRoute{Method: route.Method}, URL: route.Path, Position: pos})
			}
		}
		for _, child := range n.Children {
			visit(child, caller, variables, baseURLs, uriValues)
		}
	}
	visit(root, "", make(map[string]string), make(map[string]string), make(map[string]string))
	return calls
}

func restTemplateMethod(name string, args []*ast.Node) string {
	switch name {
	case "getForObject", "getForEntity":
		return "GET"
	case "postForObject", "postForEntity", "postForLocation":
		return "POST"
	case "put":
		return "PUT"
	case "patchForObject":
		return "PATCH"
	case "delete":
		return "DELETE"
	case "headForHeaders":
		return "HEAD"
	case "optionsForAllow":
		return "OPTIONS"
	case "exchange", "execute":
		if len(args) > 1 {
			if v := springValues(args[1], true); len(v) == 1 {
				return v[0]
			}
		}
	}
	return ""
}

func webClientMethod(name string, args []*ast.Node) string {
	switch name {
	case "get", "head", "post", "put", "patch", "delete", "options":
		return strings.ToUpper(name)
	case "method":
		if len(args) > 0 {
			if v := springValues(args[0], true); len(v) == 1 {
				return v[0]
			}
		}
	}
	return ""
}

func javaInvocation(n *ast.Node) (*ast.Node, []*ast.Node) {
	if n == nil || n.Type != "METHOD_INVOCATION" || len(n.Children) == 0 {
		return nil, nil
	}
	return n.Children[0], n.Children[1:]
}

func javaSpringCall(n *ast.Node, qualify func(string) string, baseURLs, variables, uriValues map[string]string) HTTPRoute {
	selector, args := javaInvocation(n)
	if selector == nil || len(args) == 0 {
		return HTTPRoute{}
	}
	owner, _, _ := strings.Cut(selector.QualifiedName, "-")
	owner = strings.TrimSuffix(owner, "."+selector.Name)
	owner = qualify(owner)
	if len(selector.Children) > 0 && selector.Children[0] != nil && selector.Children[0].Type == "IDENTIFIER" {
		if typ := variables[selector.Children[0].Name]; typ != "" {
			owner = typ
		}
	}
	if owner == restTemplate || owner == restOperations {
		return HTTPRoute{Method: restTemplateMethod(selector.Name, args), Path: javaSpringURI(args[0], uriValues, qualify)}
	}
	if selector.Name == "uri" && len(selector.Children) > 0 {
		verb, verbArgs := javaInvocation(selector.Children[0])
		if verb != nil {
			owner, _, _ := strings.Cut(verb.QualifiedName, "-")
			if qualify(strings.TrimSuffix(owner, "."+verb.Name)) == webClient {
				route := literalHTTPRoute(webClientMethod(verb.Name, verbArgs), args)
				if len(verb.Children) > 0 {
					route.Path = withSpringBaseURL(route.Path, springReceiverBaseURL(verb.Children[0], baseURLs, qualify))
				}
				return route
			}
		}
	}
	return HTTPRoute{}
}

func kotlinInvocation(n *ast.Node) (*ast.Node, string, []*ast.Node) {
	if n == nil || (n.Type != "DOT_QUALIFIED_EXPRESSION" && n.Type != "SAFE_ACCESS_EXPRESSION") || len(n.Children) != 2 {
		return nil, "", nil
	}
	call := n.Children[1]
	if call == nil || call.Type != "CALL_EXPRESSION" {
		return nil, "", nil
	}
	var args []*ast.Node
	for _, child := range call.Children {
		if child != nil && child.Type == "VALUE_ARGUMENT_LIST" {
			for _, arg := range child.Children {
				if arg != nil && len(arg.Children) > 0 {
					args = append(args, arg.Children[len(arg.Children)-1])
				}
			}
		}
	}
	return n.Children[0], kotlinCallName(call), args
}

// Kotlin's parser leaves inferred property types unresolved. Recognize the
// framework's WebClient factory using its imported class name.
func kotlinSpringVariableType(node *ast.Node, qualify func(string) string) string {
	if name := kotlinVariableType(node); name != "" {
		return qualify(name)
	}
	for _, child := range node.Children {
		receiver, name, _ := kotlinInvocation(child)
		if receiver != nil && receiver.Type == "REFERENCE_EXPRESSION" && qualify(receiver.Name) == webClient && name == "create" {
			return webClient
		}
	}
	return ""
}

func kotlinSpringCall(n *ast.Node, variables map[string]string, qualify func(string) string, baseURLs map[string]string) HTTPRoute {
	receiver, name, args := kotlinInvocation(n)
	if receiver == nil || len(args) == 0 {
		return HTTPRoute{}
	}
	receiverType := func(n *ast.Node) string {
		if n == nil {
			return ""
		}
		if n.Type == "REFERENCE_EXPRESSION" {
			return variables[n.Name]
		}
		if n.Type == "CALL_EXPRESSION" {
			return qualify(kotlinCallName(n))
		}
		return ""
	}
	owner := receiverType(receiver)
	if owner == restTemplate || owner == restOperations {
		return literalHTTPRoute(restTemplateMethod(name, args), args)
	}
	if name == "uri" {
		base, verb, verbArgs := kotlinInvocation(receiver)
		if receiverType(base) == webClient {
			route := literalHTTPRoute(webClientMethod(verb, verbArgs), args)
			route.Path = withSpringBaseURL(route.Path, springReceiverBaseURL(base, baseURLs, qualify))
			return route
		}
	}
	return HTTPRoute{}
}

func literalHTTPRoute(method string, args []*ast.Node) HTTPRoute {
	if method != "" && len(args) > 0 {
		if values := springValues(args[0], false); len(values) == 1 {
			return HTTPRoute{Method: method, Path: values[0]}
		}
	}
	return HTTPRoute{}
}

// httpRequestAddress preserves the authority used to identify the destination service.
func httpRequestAddress(raw string) (path, host, port string) {
	if strings.HasPrefix(raw, "/") && !strings.HasPrefix(raw, "//") {
		path, _, _ = strings.Cut(raw, "?")
		path, _, _ = strings.Cut(path, "#")
		return path, "", ""
	}
	u, err := url.Parse(raw)
	if err != nil || (u.Scheme != "http" && u.Scheme != "https") || u.Hostname() == "" {
		return "", "", ""
	}
	path = u.Path
	if path == "" {
		path = "/"
	}
	port = u.Port()
	if port == "" && (u.Hostname() == "localhost" || u.Hostname() == "127.0.0.1" || u.Hostname() == "::1") {
		if u.Scheme == "https" {
			port = "443"
		} else {
			port = "80"
		}
	}
	return path, strings.ToLower(u.Hostname()), port
}

// ResolveHTTPCalls produces ordinary reverse-reference edges from static HTTP routes.
func ResolveHTTPCalls(symbols map[string][]Symbol, calls map[string][]HTTPCall, services map[string]SpringService, connections map[string]map[string]bool) []Reference {
	byMethod := make(map[string][]struct {
		route   HTTPRoute
		id      string
		service SpringService
	})
	for path, file := range symbols {
		for _, symbol := range file {
			for _, route := range symbol.HTTPRoutes {
				byMethod[route.Method] = append(byMethod[route.Method], struct {
					route   HTTPRoute
					id      string
					service SpringService
				}{route, symbol.ID, services[path]})
			}
		}
	}
	var refs []Reference
	for path, file := range calls {
		caller := services[path]
		for _, call := range file {
			if call.URL != "" {
				raw := resolveSpringProperties(call.URL, caller.Properties)
				call.Route.Path, call.Host, call.Port = httpRequestAddress(raw)
				if call.Route.Path == "" {
					continue
				}
			}
			var automatic, explicit, explicitAuthority []Reference
			for _, method := range []string{call.Route.Method, "ANY"} {
				for _, endpoint := range byMethod[method] {
					if !springRouteMatches(springPath(endpoint.service.ContextPath, endpoint.route.Path), call.Route.Path) {
						continue
					}
					ref := Reference{Caller: call.Caller, Target: endpoint.id, Position: call.Position}
					matches := springServiceMatches(caller, endpoint.service, call)
					if clients, configured := connections[endpoint.service.Root]; configured {
						if !clients[caller.Root] {
							continue
						}
						explicit = append(explicit, ref)
						if matches {
							explicitAuthority = append(explicitAuthority, ref)
						}
					} else if matches {
						automatic = append(automatic, ref)
					}
				}
			}
			// Explicit topology disambiguates otherwise equivalent destinations. When
			// several configured services fit a path, prefer the matching authority.
			switch {
			case len(explicitAuthority) > 0:
				refs = append(refs, explicitAuthority...)
			case len(automatic) > 0:
				refs = append(refs, automatic...)
			case len(explicit) > 0 && !springLoopbackHost(call.Host):
				// An explicit connection can identify an otherwise unknown deployment alias.
				// A literal loopback port is already a concrete destination.
				refs = append(refs, explicit...)
			}
		}
	}

	return refs
}

func springRouteMatches(pattern, path string) bool {
	if pattern == path {
		return true
	}
	a, b := strings.Split(pattern, "/"), strings.Split(path, "/")
	if len(a) != len(b) {
		return false
	}
	for i, part := range a {
		if part == b[i] {
			continue
		}
		if b[i] == "" || !strings.HasPrefix(part, "{") || !strings.HasSuffix(part, "}") || strings.Contains(part, ":") {
			return false
		}
	}
	return true
}

func springLoopbackHost(host string) bool {
	return host == "localhost" || host == "127.0.0.1" || host == "::1"
}

func springServiceMatches(caller, target SpringService, call HTTPCall) bool {
	if call.Host == "" {
		return caller.Root == target.Root
	}
	switch call.Host {
	case "localhost", "127.0.0.1", "::1":
		return target.Port != "" && target.Port == call.Port
	default:
		return target.Name != "" && strings.EqualFold(target.Name, call.Host) && (call.Port == "" || target.Port == call.Port)
	}
}

func springVariableBaseURL(node *ast.Node, qualify func(string) string) string {
	for _, child := range node.Children {
		if base := springFactoryBaseURL(child, qualify); base != "" {
			return base
		}
	}
	return ""
}

func springFactoryBaseURL(node *ast.Node, qualify func(string) string) string {
	if selector, args := javaInvocation(node); selector != nil && selector.Name == "create" && len(selector.Children) > 0 && selector.Children[0] != nil && qualify(selector.Children[0].Name) == webClient {
		return literalHTTPRoute("GET", args).Path
	}
	if receiver, name, args := kotlinInvocation(node); receiver != nil && name == "create" && qualify(receiver.Name) == webClient {
		return literalHTTPRoute("GET", args).Path
	}
	return ""
}

func springReceiverBaseURL(node *ast.Node, baseURLs map[string]string, qualify func(string) string) string {
	if node == nil {
		return ""
	}
	if base := baseURLs[node.Name]; base != "" {
		return base
	}
	return springFactoryBaseURL(node, qualify)
}

func withSpringBaseURL(path, base string) string {
	if base == "" || !strings.HasPrefix(path, "/") || strings.HasPrefix(path, "//") {
		return path
	}
	return strings.TrimRight(base, "/") + path
}

// springVariableURI records @Value injection and statically traceable URI builders.
func springVariableURI(node *ast.Node, values map[string]string, qualify func(string) string) string {
	for _, annotation := range springAnnotations(node) {
		if qualify(annotation.Name) == "org.springframework.beans.factory.annotation.Value" {
			for _, arg := range annotation.Children {
				if arg != nil && arg.Type == "ASSIGNMENT" && len(arg.Children) == 2 {
					arg = arg.Children[1]
				}
				if parts := springValues(arg, false); len(parts) == 1 {
					return parts[0]
				}
			}
		}
	}
	// The initializer follows the modifiers and declared type in the Java AST.
	if node.Type == "VARIABLE" && len(node.Children) >= 3 {
		return javaSpringURI(node.Children[len(node.Children)-1], values, qualify)
	}
	return ""
}

func javaSpringURI(node *ast.Node, values map[string]string, qualify func(string) string) string {
	if node == nil {
		return ""
	}
	if parts := springValues(node, false); len(parts) == 1 {
		return parts[0]
	}
	if node.Type == "IDENTIFIER" {
		return values[node.Name]
	}
	selector, args := javaInvocation(node)
	if selector == nil || len(selector.Children) == 0 || selector.Children[0] == nil {
		return ""
	}
	receiver := selector.Children[0]
	if selector.Name == "fromUriString" && qualify(receiver.Name) == "org.springframework.web.util.UriComponentsBuilder" && len(args) == 1 {
		return javaSpringURI(args[0], values, qualify)
	}
	base := javaSpringURI(receiver, values, qualify)
	if base == "" {
		return ""
	}
	switch selector.Name {
	case "build", "toUri", "toUriString", "encode":
		if len(args) == 0 {
			return base
		}
	case "path", "pathSegment":
		if len(args) != 1 || args[0] == nil {
			return ""
		}
		part := javaSpringURI(args[0], values, qualify)
		if part == "" && args[0].Type == "IDENTIFIER" {
			part = "{" + args[0].Name + "}"
		}
		if part != "" {
			return strings.TrimRight(base, "/") + "/" + strings.TrimLeft(part, "/")
		}
	}
	return ""
}
