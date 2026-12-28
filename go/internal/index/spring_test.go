//go:build integration

package index

import (
	"context"
	"encoding/json"
	"io"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
	"github.com/seachicken/inga/go/internal/parser"
	"github.com/seachicken/inga/go/internal/source"
)

func Test_IntegrationJVMSpringParserImpact(t *testing.T) {
	home, err := filepath.Abs("../../..")
	if err != nil {
		t.Fatal(err)
	}
	if override := os.Getenv("INGA_TEST_PARSER_HOME"); override != "" {
		home = override
	}
	root := t.TempDir()
	for name, config := range map[string]string{"java": "server.port=8081\nkotlin.url=http://localhost:8082\n", "kotlin": "server.port=8082\n"} {
		dir := filepath.Join(root, name, "src/main/resources")
		if err := os.MkdirAll(dir, 0755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(filepath.Join(dir, "application.properties"), []byte(config), 0600); err != nil {
			t.Fatal(err)
		}
	}

	java := `package demo;
import org.springframework.web.bind.annotation.*;
import demo.service.S;
import org.springframework.web.client.RestTemplate;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.web.util.UriComponentsBuilder;
@RestController @RequestMapping(path={"/a","/b"}) class J {
 S service;
 @GetMapping("/{id}") void read() { service.read("x"); }
 @RequestMapping(path="/x",method={RequestMethod.POST,RequestMethod.PUT}) void write() {}
 RestTemplate rt; WebClient wc;
 @Value("${kotlin.url}") String baseUrl;
 void builtCall(String id) { var uri = UriComponentsBuilder.fromUriString(baseUrl).path("/k/").path(id).build().toUri(); rt.getForObject(uri, String.class); }
 void restCall() { rt.getForObject("http://localhost:8082/k/42", String.class); }
 void webCall() { WebClient client = WebClient.create("http://localhost:8082"); client.get().uri("/k/42").retrieve(); }
 void unrelated() { rt.postForObject("http://localhost:8082/k/42", null, String.class); }
}`
	kotlin := `package demo
import org.springframework.web.bind.annotation.*
import org.springframework.web.client.RestTemplate
import org.springframework.web.reactive.function.client.WebClient
@RestController @RequestMapping(path=["/k"]) class K(val rt: RestTemplate, val wc: WebClient) {
 @GetMapping("/{id}") fun read() {}
 @RequestMapping(path=["/x"],method=[RequestMethod.POST,RequestMethod.PUT]) fun write() {}
 fun restCall() { rt.getForObject("http://localhost:8081/a/42", String::class.java) }
 fun webCall() { val client = WebClient.create("http://localhost:8081"); client.get().uri("/b/42").retrieve() }
 fun unrelated() { rt.getForObject("https://example.com/a/42", String::class.java) }
}`
	service := `package demo.service; public class S { public void read(String id) {} }`
	workspace := NewWorkspace(root)
	for _, file := range []struct {
		path, content string
		language      source.Language
	}{{"java/src/main/java/J.java", java, source.Java}, {"java/src/main/java/demo/service/S.java", service, source.Java}, {"kotlin/src/main/kotlin/K.kt", kotlin, source.Kotlin}} {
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
	for _, test := range []struct {
		path, content, fragment string
		want                    []string
	}{
		{"java/src/main/java/demo/service/S.java", service, "void read", []string{"demo.J.read", "demo.K.restCall", "demo.K.webCall", "demo.service.S.read-java.lang.String"}},
		{"java/src/main/java/J.java", java, "void read", []string{"demo.J.read", "demo.K.restCall", "demo.K.webCall"}},
		{"kotlin/src/main/kotlin/K.kt", kotlin, "fun read", []string{"demo.J.builtCall-java.lang.String", "demo.J.restCall", "demo.J.webCall", "demo.K.read"}},
		{"java/src/main/java/J.java", java, "path={", []string{"demo.J.read", "demo.J.write", "demo.K.restCall", "demo.K.webCall"}},
	} {
		offset := strings.Index(test.content, test.fragment)
		if got := workspace.Impact(test.path, offset, offset+1); !reflect.DeepEqual(got, test.want) {
			t.Errorf("%s %s: got %v, want %v", test.path, test.fragment, got, test.want)
		}
	}
	for _, loc := range workspace.Locations([]string{"demo.J.write", "demo.K.write"}) {
		if loc.Symbol.ID == "demo.J.write" {
			want := []analyzer.HTTPRoute{{Method: "POST", Path: "/a/x"}, {Method: "PUT", Path: "/a/x"}, {Method: "POST", Path: "/b/x"}, {Method: "PUT", Path: "/b/x"}}
			if !reflect.DeepEqual(loc.Symbol.HTTPRoutes, want) {
				t.Errorf("Java routes: %v", loc.Symbol.HTTPRoutes)
			}
		} else if want := []analyzer.HTTPRoute{{Method: "POST", Path: "/k/x"}, {Method: "PUT", Path: "/k/x"}}; !reflect.DeepEqual(loc.Symbol.HTTPRoutes, want) {
			t.Errorf("Kotlin routes: %v", loc.Symbol.HTTPRoutes)
		}
	}
}

func Test_IntegrationJVMSpringInterfaceImplementationImpact(t *testing.T) {
	home, err := filepath.Abs("../../..")
	if err != nil {
		t.Fatal(err)
	}
	if override := os.Getenv("INGA_TEST_PARSER_HOME"); override != "" {
		home = override
	}
	root := t.TempDir()
	process, err := parser.StartLanguage(context.Background(), io.Discard, home, source.Java)
	if err != nil {
		t.Fatal(err)
	}
	defer process.Close()
	workspace := NewWorkspace(root)
	files := map[string]string{
		"Service.java":      `package demo; public interface Service { void work(); }`,
		"ChildService.java": `package demo; public interface ChildService extends Service {}`,
		"Impl.java":         `package demo; public class Impl implements ChildService, Runnable { public void run() {} public void work() {} }`,
		"Other.java":        `package demo; public class Other { public void work() {} }`,
		"Controller.java":   `package demo; import org.springframework.web.bind.annotation.*; @RestController public class Controller { private final ChildService service; public Controller(ChildService service) { this.service = service; } @GetMapping("/work") public void handle() { service.work(); } }`,
	}
	for path, content := range files {
		if err := os.WriteFile(filepath.Join(root, path), []byte(content), 0600); err != nil {
			t.Fatal(err)
		}
		if err := workspace.Update(path, func(path string) (json.RawMessage, error) { return process.ParseFile(source.Java, path, nil) }); err != nil {
			t.Fatal(err)
		}
	}
	start := strings.Index(files["Impl.java"], "void work")
	want := []string{"demo.Controller.handle", "demo.Impl.work", "demo.Service.work"}
	if got := workspace.Impact("Impl.java", start, start+1); !reflect.DeepEqual(got, want) {
		t.Fatalf("got %v, want %v", got, want)
	}
}

func Test_IntegrationJVMFieldImpact(t *testing.T) {
	home, err := filepath.Abs("../../..")
	if err != nil {
		t.Fatal(err)
	}
	if override := os.Getenv("INGA_TEST_PARSER_HOME"); override != "" {
		home = override
	}
	for _, test := range []struct {
		path, content string
		language      source.Language
	}{
		{"Request.java", "package demo;\nclass Request {\n String topic;\n String brokerId;\n String readTopic() { return topic; }\n String readBroker() { return this.brokerId; }\n String handler() { return readBroker(); }\n String shadow(String brokerId) { return brokerId; }\n}\n", source.Java},
		{"Request.kt", "package demo\ndata class Request(\n val topic: String,\n val brokerId: String\n) {\n fun readTopic(): String { return topic }\n fun readBroker(): String { return this.brokerId }\n fun handler(): String { return readBroker() }\n fun shadow(brokerId: String): String { return brokerId }\n}\n", source.Kotlin},
	} {
		t.Run(test.path, func(t *testing.T) {
			root := t.TempDir()
			process, err := parser.StartLanguage(context.Background(), io.Discard, home, test.language)
			if err != nil {
				t.Fatal(err)
			}
			defer process.Close()
			if err := os.WriteFile(filepath.Join(root, test.path), []byte(test.content), 0600); err != nil {
				t.Fatal(err)
			}
			workspace := NewWorkspace(root)
			if err := workspace.Update(test.path, func(path string) (json.RawMessage, error) { return process.ParseFile(test.language, path, nil) }); err != nil {
				t.Fatal(err)
			}
			start := strings.Index(test.content, "brokerId")
			got := map[string]bool{}
			for _, location := range workspace.Locations(workspace.Impact(test.path, start, start+len("brokerId"))) {
				got[location.Symbol.Name] = true
			}
			for _, want := range []string{"brokerId", "readBroker", "handler"} {
				if !got[want] {
					t.Errorf("missing %s: %v", want, got)
				}
			}
			if len(got) != 3 {
				t.Errorf("unexpected impact: %v", got)
			}
		})
	}
}
