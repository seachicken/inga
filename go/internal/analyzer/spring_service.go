package analyzer

import (
	"bufio"
	"os"
	"path/filepath"
	"sort"
	"strconv"
	"strings"

	"gopkg.in/yaml.v3"
)

// SpringService identifies a Spring Boot source module and its default HTTP listener.
type SpringService struct {
	Root        string
	Name        string
	Port        string
	ContextPath string
	Properties  map[string]string
}

// SpringServices reads the default configuration of each source module represented in paths.
func SpringServices(root string, paths []string) map[string]SpringService {
	services := make(map[string]SpringService)
	modules := make(map[string]SpringService)
	for _, path := range paths {
		if ext := filepath.Ext(path); ext != ".java" && ext != ".kt" {
			continue
		}
		module := springModule(root, path)
		service, ok := modules[module]
		if !ok {
			service = readSpringService(root, module)
			modules[module] = service
		}
		services[path] = service
	}
	return services
}

func springModule(root, path string) string {
	dir := filepath.Dir(path)
	for dir != "." && dir != filepath.Dir(dir) {
		if filepath.Base(dir) == "src" {
			return filepath.ToSlash(filepath.Dir(dir))
		}
		for _, marker := range []string{"pom.xml", "build.gradle", "build.gradle.kts"} {
			if _, err := os.Stat(filepath.Join(root, dir, marker)); err == nil {
				return filepath.ToSlash(dir)
			}
		}
		dir = filepath.Dir(dir)
	}
	return "."
}

func readSpringService(root, module string) SpringService {
	service := SpringService{Root: module, Port: "8080"}
	values := make(map[string]string)
	for _, dir := range []string{filepath.Join(root, module, "src/main/resources"), filepath.Join(root, module, "src/main/resources/config"), filepath.Join(root, module), filepath.Join(root, module, "config")} {
		for _, filename := range []string{"application.yaml", "application.yml", "application.properties"} {
			data, err := os.ReadFile(filepath.Join(dir, filename))
			if err != nil {
				continue
			}
			if filename == "application.properties" {
				scanner := bufio.NewScanner(strings.NewReader(string(data)))
				for scanner.Scan() {
					line := strings.TrimSpace(scanner.Text())
					if line == "" || strings.HasPrefix(line, "#") || strings.HasPrefix(line, "!") {
						continue
					}
					key, value, ok := strings.Cut(line, "=")
					if !ok {
						key, value, ok = strings.Cut(line, ":")
					}
					if ok {
						values[strings.TrimSpace(key)] = strings.TrimSpace(value)
					}
				}
			} else {
				var document map[string]any
				if yaml.Unmarshal(data, &document) == nil {
					flattenSpringYAML(values, "", document)
				}
			}
		}
	}
	service.Properties = values
	service.Name = values["spring.application.name"]
	if value, ok := values["server.port"]; ok {
		service.Port = value
	}
	if port, err := strconv.Atoi(service.Port); err != nil || port <= 0 || port > 65535 {
		service.Port = ""
	}
	service.ContextPath = values["server.servlet.context-path"]
	if strings.Contains(service.ContextPath, "${") {
		service.ContextPath = ""
	}
	return service
}

func flattenSpringYAML(values map[string]string, prefix string, document map[string]any) {
	for key, value := range document {
		name := prefix + key
		switch value := value.(type) {
		case map[string]any:
			flattenSpringYAML(values, name+".", value)
		case string:
			values[name] = value
		case int:
			values[name] = strconv.Itoa(value)
		}
	}
}

// SpringModulePaths provides workspace-relative module paths to configuration clients.
func SpringModulePaths(root string, paths []string) []string {
	seen := make(map[string]bool)
	for _, path := range paths {
		if ext := filepath.Ext(path); ext == ".java" || ext == ".kt" {
			seen[springModule(root, path)] = true
		}
	}
	result := make([]string, 0, len(seen))
	for module := range seen {
		result = append(result, module)
	}
	sort.Strings(result)
	return result
}

// resolveSpringProperties substitutes statically available Spring placeholders.
func resolveSpringProperties(value string, properties map[string]string) string {
	for i := 0; i < 16; i++ {
		start := strings.Index(value, "${")
		if start < 0 {
			return value
		}
		tail := value[start+2:]
		key, remaining, ok := strings.Cut(tail, "}")
		if !ok {
			return ""
		}
		key, fallback, _ := strings.Cut(key, ":")
		replacement, ok := properties[key]
		if !ok {
			replacement = fallback
		}
		if replacement == "" {
			return ""
		}
		value = value[:start] + replacement + remaining
	}
	return ""
}
