// Package config handles Inga's workspace service topology configuration.
package config

import (
	"fmt"
	"os"
	"path/filepath"

	"gopkg.in/yaml.v3"
)

type Client struct {
	Path string `json:"path" yaml:"path"`
}
type Server struct {
	Path    string   `json:"path" yaml:"path"`
	Clients []Client `json:"clients" yaml:"clients"`
}
type Config struct {
	Servers []Server `json:"servers" yaml:"servers"`
}

// Load prefers the workspace file, falling back to Inga's output directory.
func Load(root, output string) (Config, string, error) {
	target := filepath.Join(output, ".inga.yml")
	for _, path := range []string{filepath.Join(root, ".inga.yml"), target} {
		data, err := os.ReadFile(path)
		if os.IsNotExist(err) {
			continue
		}
		if err != nil {
			return Config{}, path, err
		}
		var config Config
		if err := yaml.Unmarshal(data, &config); err != nil {
			return Config{}, path, fmt.Errorf("%s: %w", path, err)
		}
		if err := config.Normalize(); err != nil {
			return Config{}, path, fmt.Errorf("%s: %w", path, err)
		}
		return config, path, nil
	}
	return Config{Servers: []Server{}}, target, nil
}

// Normalize accepts the trailing slashes used by the legacy server configuration.
func (c *Config) Normalize() error {
	if c.Servers == nil {
		c.Servers = []Server{}
	}
	seen := make(map[string]bool)
	for i := range c.Servers {
		server := &c.Servers[i]
		if !filepath.IsLocal(server.Path) {
			return fmt.Errorf("invalid server path %q", server.Path)
		}
		server.Path = filepath.ToSlash(filepath.Clean(server.Path))
		if seen[server.Path] {
			return fmt.Errorf("duplicate server path %q", server.Path)
		}
		seen[server.Path] = true
		if server.Clients == nil {
			server.Clients = []Client{}
		}
		for j := range server.Clients {
			client := &server.Clients[j]
			if !filepath.IsLocal(client.Path) {
				return fmt.Errorf("invalid client path %q", client.Path)
			}
			client.Path = filepath.ToSlash(filepath.Clean(client.Path))
		}
	}
	return nil
}

func (c Config) Save(path string) error {
	data, err := yaml.Marshal(c)
	if err != nil {
		return err
	}
	if err := os.MkdirAll(filepath.Dir(path), 0755); err != nil {
		return err
	}
	file, err := os.CreateTemp(filepath.Dir(path), ".inga-config-*")
	if err != nil {
		return err
	}
	defer os.Remove(file.Name())
	if _, err := file.Write(data); err != nil {
		file.Close()
		return err
	}
	if err := file.Close(); err != nil {
		return err
	}
	return os.Rename(file.Name(), path)
}

// Connections returns explicit allowed client modules for each configured server.
func (c Config) Connections() map[string]map[string]bool {
	result := make(map[string]map[string]bool, len(c.Servers))
	for _, server := range c.Servers {
		clients := make(map[string]bool)
		for _, client := range server.Clients {
			clients[client.Path] = true
		}
		result[server.Path] = clients
	}
	return result
}
