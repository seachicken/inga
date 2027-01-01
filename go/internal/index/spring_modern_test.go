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

func Test_IntegrationSpringModernHTTPClients(t *testing.T) {
	home := os.Getenv("INGA_TEST_PARSER_HOME")
	if home == "" {
		home, _ = filepath.Abs("../../..")
	}
	root := t.TempDir()
	workspace := NewWorkspace(root)
	workspace.SetHTTPConnections(map[string]map[string]bool{"server": {"client": true}})
	// language=JAVA
	server := `package demo;
import org.springframework.web.bind.annotation.*;

@RestController
class Server {
    @GetMapping("/items/{id}")
    void read() {}
}`

	// language=JAVA
	javaClient := `package demo;
import org.springframework.web.client.RestClient;
import org.springframework.web.service.annotation.*;

@HttpExchange("/items")
interface Client {
    @GetExchange("/{id}")
    String read(String id);
}

class Caller {
    Client client;

    void viaInterface() {
        client.read("1");
    }

    void viaRestClient() {
        RestClient rc = RestClient.create("http://localhost:8080");
        rc.get().uri("/items/1").retrieve();
    }

    void viaBuilder() {
        RestClient.builder()
            .baseUrl("http://localhost:8080")
            .build()
            .get()
            .uri("/items/1")
            .retrieve();
    }
}`

	// language=kotlin
	kotlinClient := `package demo
import org.springframework.web.client.RestClient
import org.springframework.web.service.annotation.HttpExchange
import org.springframework.web.service.annotation.GetExchange

@HttpExchange("/items")
interface KClient {
    @GetExchange("/{id}")
    fun read(id: String): String
}

class KCaller(val client: KClient) {
    fun viaInterface() {
        client.read("1")
    }

    fun viaRestClient() {
        val rc = RestClient.create("http://localhost:8080")
        rc.get().uri("/items/1").retrieve()
    }

    fun viaBuilder() {
        RestClient.builder()
            .baseUrl("http://localhost:8080")
            .build()
            .get()
            .uri("/items/1")
            .retrieve()
    }
}`

	for _, file := range []struct {
		path, content string
		language      source.Language
	}{
		{"server/src/main/java/Server.java", server, source.Java},
		{"client/src/main/java/Client.java", javaClient, source.Java},
		{"client/src/main/kotlin/KClient.kt", kotlinClient, source.Kotlin},
	} {
		process, err := parser.StartLanguage(context.Background(), io.Discard, home, file.language)
		if err != nil {
			t.Fatal(err)
		}
		defer process.Close()
		if err := os.MkdirAll(filepath.Dir(filepath.Join(root, file.path)), 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(filepath.Join(root, file.path), []byte(file.content), 0600); err != nil {
			t.Fatal(err)
		}
		if err := workspace.Update(file.path, func(path string) (json.RawMessage, error) { return process.ParseFile(file.language, path, nil) }); err != nil {
			t.Fatal(err)
		}
	}
	data, err := os.ReadFile(filepath.Join(root, "server/src/main/java/Server.java"))
	if err != nil {
		t.Fatal(err)
	}
	pos := strings.Index(string(data), "void read")
	got := workspace.Impact("server/src/main/java/Server.java", pos, pos+1)
	for _, want := range []string{"demo.Caller.viaInterface", "demo.Caller.viaRestClient", "demo.Caller.viaBuilder", "demo.KCaller.viaInterface", "demo.KCaller.viaRestClient", "demo.KCaller.viaBuilder"} {
		if !slices.Contains(got, want) {
			t.Errorf("missing %s in %v", want, got)
		}
	}
}
