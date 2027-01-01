//go:build integration

package index

import (
	"context"
	"encoding/json"
	"io"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/seachicken/inga/go/internal/parser"
	"github.com/seachicken/inga/go/internal/source"
)

func Test_IntegrationSpringHTTPServiceGroups(t *testing.T) {
	home := os.Getenv("INGA_TEST_PARSER_HOME")
	if home == "" {
		home, _ = filepath.Abs("../../..")
	}
	root := t.TempDir()
	workspace := NewWorkspace(root)

	// language=JAVA
	server := `package demo.server;
import org.springframework.web.bind.annotation.*;
@RestController
class Server {
    @GetMapping("/api/items/{id}")
    void read() {}
}`
	// language=JAVA
	javaClients := `package demo.clients;
import org.springframework.web.service.annotation.*;
@HttpExchange("/items")
interface JavaClient {
    @GetExchange("/{id}")
    String read(String id);
}
interface OtherClient {
    @GetExchange("/items/{id}")
    String read(String id);
}
class JavaCaller {
    JavaClient client;
    OtherClient other;
    void read() { client.read("1"); }
    void readOther() { other.read("1"); }
}`
	// language=JAVA
	javaConfig := `package demo.config;
import demo.clients.JavaClient;
import demo.clients.OtherClient;
import org.springframework.web.service.registry.ImportHttpServices;
@ImportHttpServices(group = "orders", types = JavaClient.class)
@ImportHttpServices(OtherClient.class)
class Config {}`
	// language=kotlin
	kotlinClients := `package demo.kotlin
import org.springframework.web.service.annotation.GetExchange
interface KotlinClient {
    @GetExchange("/items/{id}")
    fun read(id: String): String
}
class KotlinCaller(val client: KotlinClient) {
    fun read() { client.read("1") }
}`
	// language=kotlin
	kotlinConfig := `package demo.config
import demo.kotlin.KotlinClient
import org.springframework.web.service.registry.ImportHttpServices
@ImportHttpServices(group = "orders", basePackageClasses = [KotlinClient::class])
class KotlinConfig`
	for path, content := range map[string]string{
		"orders/src/main/resources/application.properties": "server.port=8081\n",
		"other/src/main/resources/application.properties":  "server.port=8082\n",
		"client/src/main/resources/application.yml": `spring:
  http:
    serviceclient:
      orders:
        base-url: '${orders.url}'
      default:
        base-url: http://localhost:8082/api
orders:
  url: http://localhost:8081/api
`,
	} {
		absolute := filepath.Join(root, path)
		if err := os.MkdirAll(filepath.Dir(absolute), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(absolute, []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
	}
	for _, file := range []struct {
		path, content string
		language      source.Language
	}{
		{"orders/src/main/java/Server.java", server, source.Java},
		{"other/src/main/java/Server.java", strings.ReplaceAll(server, "demo.server", "demo.other"), source.Java},
		{"client/src/main/java/JavaClient.java", javaClients, source.Java},
		{"client/src/main/java/Config.java", javaConfig, source.Java},
		{"client/src/main/kotlin/KotlinClient.kt", kotlinClients, source.Kotlin},
		{"client/src/main/kotlin/KotlinConfig.kt", kotlinConfig, source.Kotlin},
	} {
		process, err := parser.StartLanguage(context.Background(), io.Discard, home, file.language)
		if err != nil {
			t.Fatal(err)
		}
		defer process.Close()
		absolute := filepath.Join(root, file.path)
		if err := os.MkdirAll(filepath.Dir(absolute), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(absolute, []byte(file.content), 0600); err != nil {
			t.Fatal(err)
		}
		if err := workspace.Update(file.path, func(path string) (json.RawMessage, error) { return process.ParseFile(file.language, path, nil) }); err != nil {
			t.Fatal(err)
		}
	}
	verify := func() {
		for _, test := range []struct {
			path, content string
			want, absent  []string
		}{
			{"orders/src/main/java/Server.java", server, []string{"demo.clients.JavaCaller.read", "demo.kotlin.KotlinCaller.read"}, []string{"demo.clients.JavaCaller.readOther"}},
			{"other/src/main/java/Server.java", strings.ReplaceAll(server, "demo.server", "demo.other"), []string{"demo.clients.JavaCaller.readOther"}, []string{"demo.clients.JavaCaller.read", "demo.kotlin.KotlinCaller.read"}},
		} {
			pos := strings.Index(test.content, "void read")
			got := workspace.Impact(test.path, pos, pos+1)
			for _, want := range test.want {
				if !slices.Contains(got, want) {
					t.Errorf("%s: missing %s in %v", test.path, want, got)
				}
			}
			for _, absent := range test.absent {
				if slices.Contains(got, absent) {
					t.Errorf("%s: unexpected %s in %v", test.path, absent, got)
				}
			}
		}
	}
	verify()

	// Change the registration without modifying the service interface.
	process, err := parser.StartLanguage(context.Background(), io.Discard, home, source.Kotlin)
	if err != nil {
		t.Fatal(err)
	}
	defer process.Close()
	path := "client/src/main/kotlin/KotlinConfig.kt"
	for _, attribute := range []string{`basePackages = ["demo.kotlin"]`, `types = [KotlinClient::class]`} {
		content := strings.ReplaceAll(kotlinConfig, "basePackageClasses = [KotlinClient::class]", attribute)
		if err := os.WriteFile(filepath.Join(root, path), []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
		if err := workspace.Update(path, func(path string) (json.RawMessage, error) { return process.ParseFile(source.Kotlin, path, nil) }); err != nil {
			t.Fatal(err)
		}
		verify()
	}

	// Changing the configured URL must rebuild the edges from cached declarations.
	if err := os.WriteFile(filepath.Join(root, "client/src/main/resources/application.yml"), []byte(`spring:
  http:
    serviceclient:
      orders:
        base-url: http://localhost:8082/api
      default:
        base-url: http://localhost:8082/api
`), 0600); err != nil {
		t.Fatal(err)
	}
	workspace.SetHTTPConnections(nil)
	pos := strings.Index(server, "void read")
	got := workspace.Impact("orders/src/main/java/Server.java", pos, pos+1)
	if slices.Contains(got, "demo.clients.JavaCaller.read") || slices.Contains(got, "demo.kotlin.KotlinCaller.read") {
		t.Errorf("stale HTTP group edges: %v", got)
	}
}
