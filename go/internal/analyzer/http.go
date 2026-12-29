package analyzer

import (
	"net/url"
	"strings"
)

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
func ResolveHTTPCalls(symbols map[string][]Symbol, calls map[string][]HTTPCall, services map[string]HTTPService, connections map[string]map[string]bool) []Reference {
	byMethod := make(map[string][]struct {
		route   HTTPRoute
		id      string
		service HTTPService
	})
	for path, file := range symbols {
		for _, symbol := range file {
			for _, route := range symbol.HTTPRoutes {
				byMethod[route.Method] = append(byMethod[route.Method], struct {
					route   HTTPRoute
					id      string
					service HTTPService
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
					if !httpRouteMatches(springPath(endpoint.service.ContextPath, endpoint.route.Path), call.Route.Path) {
						continue
					}
					ref := Reference{Caller: call.Caller, Target: endpoint.id, Position: call.Position}
					matches := httpServiceMatches(caller, endpoint.service, call)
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
			case len(explicit) > 0 && !httpLoopbackHost(call.Host):
				// An explicit connection can identify an otherwise unknown deployment alias.
				// A literal loopback port is already a concrete destination.
				refs = append(refs, explicit...)
			}
		}
	}

	return refs
}

func httpRouteMatches(pattern, path string) bool {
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

func httpLoopbackHost(host string) bool {
	return host == "localhost" || host == "127.0.0.1" || host == "::1"
}

func httpServiceMatches(caller, target HTTPService, call HTTPCall) bool {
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
