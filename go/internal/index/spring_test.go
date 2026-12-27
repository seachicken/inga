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

func Test_SpringParserImpact(t *testing.T) {
	home, err := filepath.Abs("../../..")
	if err != nil {
		t.Fatal(err)
	}
	if override := os.Getenv("INGA_TEST_PARSER_HOME"); override != "" {
		home = override
	}
	if _, err := os.Stat(filepath.Join(home, "libs", "ktparser.jar")); os.IsNotExist(err) {
		t.Skip("parser JARs unavailable")
	}
	root := t.TempDir()
	java := `package demo;
import org.springframework.web.bind.annotation.*;
import org.springframework.web.client.RestTemplate;
import org.springframework.web.reactive.function.client.WebClient;
@RestController @RequestMapping(path={"/a","/b"}) class J {
 @GetMapping("/{id}") void read() {}
 @RequestMapping(path="/x",method={RequestMethod.POST,RequestMethod.PUT}) void write() {}
 RestTemplate rt; WebClient wc;
 void restCall() { rt.getForObject("http://localhost:8080/k/42", String.class); }
 void webCall() { WebClient client = WebClient.create("http://localhost:8080"); client.get().uri("/k/42").retrieve(); }
 void unrelated() { rt.postForObject("http://localhost:8080/k/42", null, String.class); }
}`
	kotlin := `package demo
import org.springframework.web.bind.annotation.*
import org.springframework.web.client.RestTemplate
import org.springframework.web.reactive.function.client.WebClient
@RestController @RequestMapping(path=["/k"]) class K(val rt: RestTemplate, val wc: WebClient) {
 @GetMapping("/{id}") fun read() {}
 @RequestMapping(path=["/x"],method=[RequestMethod.POST,RequestMethod.PUT]) fun write() {}
 fun restCall() { rt.getForObject("http://localhost:8080/a/42", String::class.java) }
 fun webCall() { val client = WebClient.create("http://localhost:8080"); client.get().uri("/b/42").retrieve() }
 fun unrelated() { rt.getForObject("https://example.com/a/42", String::class.java) }
}`
	workspace := NewWorkspace(root)
	for _, file := range []struct {
		path, content string
		language      source.Language
	}{{"J.java", java, source.Java}, {"K.kt", kotlin, source.Kotlin}} {
		process, err := parser.StartLanguage(context.Background(), io.Discard, home, file.language)
		if err != nil {
			t.Fatal(err)
		}
		defer process.Close()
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
		{"J.java", java, "void read", []string{"demo.J.read", "demo.K.restCall", "demo.K.webCall"}},
		{"K.kt", kotlin, "fun read", []string{"demo.J.restCall", "demo.J.webCall", "demo.K.read"}},
		{"J.java", java, "path={", []string{"demo.J.read", "demo.J.write", "demo.K.restCall", "demo.K.webCall"}},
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
