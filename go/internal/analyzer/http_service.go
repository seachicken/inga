package analyzer

import (
	"github.com/seachicken/inga/go/internal/source"
	"os"
	"path/filepath"
	"sort"
)

// HTTPService describes a module's HTTP listener and address configuration.
type HTTPService struct {
	Root        string
	Name        string
	Port        string
	ContextPath string
	Properties  map[string]string
}
type SpringService = HTTPService

type httpServiceProvider struct {
	supports func(string) bool
	module   func(string, string) string
	read     func(string, string) HTTPService
}

var httpServiceProviders = []httpServiceProvider{
	{supports: func(path string) bool { ext := filepath.Ext(path); return ext == ".java" || ext == ".kt" }, module: springModule, read: readSpringService},
	{supports: source.IsTypeScript, module: typeScriptModule, read: func(_, module string) HTTPService { return HTTPService{Root: module} }},
}

func HTTPServices(root string, paths []string) map[string]HTTPService {
	services := make(map[string]HTTPService)
	for _, provider := range httpServiceProviders {
		modules := make(map[string]HTTPService)
		directories := make(map[string]HTTPService)
		for _, path := range paths {
			if !provider.supports(path) {
				continue
			}
			dir := filepath.Dir(path)
			service, ok := directories[dir]
			if !ok {
				module := provider.module(root, path)
				service, ok = modules[module]
				if !ok {
					service = provider.read(root, module)
					modules[module] = service
				}
				directories[dir] = service
			}
			services[path] = service
		}
	}
	return services
}
func SpringServices(root string, paths []string) map[string]SpringService {
	return HTTPServices(root, paths)
}
func HTTPModulePaths(root string, paths []string) []string {
	seen := make(map[string]bool)
	for _, provider := range httpServiceProviders {
		for _, path := range paths {
			if provider.supports(path) {
				seen[provider.module(root, path)] = true
			}
		}
	}
	result := make([]string, 0, len(seen))
	for module := range seen {
		result = append(result, module)
	}
	sort.Strings(result)
	return result
}
func SpringModulePaths(root string, paths []string) []string { return HTTPModulePaths(root, paths) }
func typeScriptModule(root, path string) string {
	dir := filepath.Dir(path)
	for dir != "." && dir != filepath.Dir(dir) {
		if _, err := os.Stat(filepath.Join(root, dir, "package.json")); err == nil {
			return filepath.ToSlash(dir)
		}
		dir = filepath.Dir(dir)
	}
	return "."
}
