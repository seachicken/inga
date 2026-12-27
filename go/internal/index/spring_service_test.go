package index

import (
	"os"
	"path/filepath"
	"reflect"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
)

func Test_SpringServiceImpact(t *testing.T) {
	root := t.TempDir()
	for name, content := range map[string]string{
		"orders/src/main/resources/application.yml":         "spring:\n  application:\n    name: orders\nserver:\n  port: 8081\n  servlet:\n    context-path: /api\n",
		"billing/src/main/resources/application.properties": "spring.application.name=billing\nserver.port=8082\nserver.servlet.context-path=/api\n",
	} {
		path := filepath.Join(root, name)
		if err := os.MkdirAll(filepath.Dir(path), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
	}
	workspace := NewWorkspace(root)
	endpoint := func(id string) analyzer.Analysis {
		return analyzer.Analysis{Symbols: []analyzer.Symbol{{ID: id, Name: id, Start: 1, End: 20, HTTPRoutes: []analyzer.HTTPRoute{{Method: "GET", Path: "/items/{id}"}}}}}
	}
	workspace.ReplaceAnalysis("orders/src/main/java/Orders.java", endpoint("orders"))
	workspace.ReplaceAnalysis("billing/src/main/kotlin/Billing.kt", endpoint("billing"))
	workspace.ReplaceAnalysis("client/src/main/java/Client.java", analyzer.Analysis{HTTPCalls: []analyzer.HTTPCall{
		{Caller: "byPort", Host: "localhost", Port: "8081", Route: analyzer.HTTPRoute{Method: "GET", Path: "/api/items/42"}},
		{Caller: "byName", Host: "billing", Port: "8082", Route: analyzer.HTTPRoute{Method: "GET", Path: "/api/items/42"}},
		{Caller: "wrongNamedPort", Host: "billing", Port: "80", Route: analyzer.HTTPRoute{Method: "GET", Path: "/api/items/42"}},
		{Caller: "byDiscoveryName", Host: "billing", Route: analyzer.HTTPRoute{Method: "GET", Path: "/api/items/42"}},
		{Caller: "wrongPort", Host: "localhost", Port: "9999", Route: analyzer.HTTPRoute{Method: "GET", Path: "/api/items/42"}},
		{Caller: "unknownHost", Host: "example.com", Port: "8081", Route: analyzer.HTTPRoute{Method: "GET", Path: "/api/items/42"}},
		{Caller: "relative", Route: analyzer.HTTPRoute{Method: "GET", Path: "/api/items/42"}},
	}})
	for path, want := range map[string][]string{"orders/src/main/java/Orders.java": {"byPort", "orders"}, "billing/src/main/kotlin/Billing.kt": {"billing", "byDiscoveryName", "byName"}} {
		if got := workspace.Impact(path, 5, 5); !reflect.DeepEqual(got, want) {
			t.Errorf("%s: got %v, want %v", path, got, want)
		}
	}
	workspace.SetHTTPConnections(map[string]map[string]bool{"orders": {"client": true}})
	if got := workspace.Impact("billing/src/main/kotlin/Billing.kt", 5, 5); !reflect.DeepEqual(got, []string{"billing", "byDiscoveryName", "byName"}) {
		t.Errorf("explicit topology diverted a request with a different authority: %v", got)
	}

}

func Test_ExplicitSpringServiceConnections(t *testing.T) {
	workspace := NewWorkspace(t.TempDir())
	for _, module := range []string{"orders", "billing"} {
		path := module + "/src/main/java/Controller.java"
		workspace.ReplaceAnalysis(path, analyzer.Analysis{Symbols: []analyzer.Symbol{{ID: module, Start: 1, End: 20, HTTPRoutes: []analyzer.HTTPRoute{{Method: "GET", Path: "/items"}}}}})
	}
	workspace.ReplaceAnalysis("client/src/main/java/Client.java", analyzer.Analysis{HTTPCalls: []analyzer.HTTPCall{{Caller: "client", Host: "localhost", Port: "8080", Route: analyzer.HTTPRoute{Method: "GET", Path: "/items"}}, {Caller: "viaAlias", Host: "remote-alias", Route: analyzer.HTTPRoute{Method: "GET", Path: "/items"}}}})
	workspace.SetHTTPConnections(map[string]map[string]bool{"orders": {"client": true}})
	for path, want := range map[string][]string{"orders/src/main/java/Controller.java": {"client", "orders", "viaAlias"}, "billing/src/main/java/Controller.java": {"billing"}} {
		if got := workspace.Impact(path, 5, 5); !reflect.DeepEqual(got, want) {
			t.Errorf("%s: got %v, want %v", path, got, want)
		}
	}
	workspace.SetHTTPConnections(map[string]map[string]bool{"orders": {}, "billing": {"client": true}})
	if got := workspace.Impact("orders/src/main/java/Controller.java", 5, 5); !reflect.DeepEqual(got, []string{"orders"}) {
		t.Errorf("after config update: %v", got)
	}
	if got := workspace.Impact("billing/src/main/java/Controller.java", 5, 5); !reflect.DeepEqual(got, []string{"billing", "client", "viaAlias"}) {
		t.Errorf("after config update: %v", got)
	}
}
