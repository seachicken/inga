//go:build e2e

package main

import (
	"bytes"
	"context"
	"encoding/json"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/seachicken/inga/go/internal/report"
	"github.com/seachicken/inga/go/internal/server"
)

type projectImpactCase struct {
	name, project, path, changed, caller, method string
	cli                                          bool
}

// JVM CLI and language server reports against the original project fixtures.
func Test_E2EJVMProjectImpact(t *testing.T) {
	testProjectImpact(t, "src/main/java/**", "", []projectImpactCase{
		{"Lambda", "general", "src/main/java/p1/LambdaHelper.java", "void method(String p)", "src/main/java/p1/LambdaReference.java", "method", false},
		{"LambdaCLI", "general", "src/main/java/p1/LambdaHelper.java", "void method(String p)", "src/main/java/p1/LambdaReference.java", "method", true},
		{"StaticMethodReference", "general", "src/main/java/p1/MethodReferencesReference.java", "void staticMethod(String p)", "src/main/java/p1/MethodReferencesReference.java", "staticMethodRef", false},
		{"InstanceMethodReference", "general", "src/main/java/p1/MethodReferencesReference.java", "void instanceMethod(String p)", "src/main/java/p1/MethodReferencesReference.java", "instanceMethodRef", false},
		{"SpringConstructorReference", "spring-boot-realworld-example-app", "src/main/java/io/spring/core/article/Tag.java", "public Tag(String name)", "src/main/java/io/spring/core/article/Article.java", "Article", false},
	})
}

func Test_E2ETypeScriptProjectImpact(t *testing.T) {
	testProjectImpact(t, "src/**", "**/*.test.*", []projectImpactCase{
		{"ReactJSX", "react-typescript-todo", "src/functions.ts", "let result = ''", "src/App/NewTodoInput/index.tsx", "input", true},
		{"NestJSController", "nestjs-realworld-example-app-prisma", "src/article/article.service.ts", "const andQueries = this.buildFindAllQuery(query)", "src/article/article.controller.ts", "findAll", false},
	})
}

func testProjectImpact(t *testing.T, include, exclude string, cases []projectImpactCase) {
	repository, err := filepath.Abs("../../..")
	if err != nil {
		t.Fatal(err)
	}
	home := repository
	if override := os.Getenv("INGA_TEST_PARSER_HOME"); override != "" {
		home = override
	}
	fixtures := filepath.Join(repository, "test", "fixtures")
	if override := os.Getenv("INGA_TEST_FIXTURES"); override != "" {
		fixtures = override
	}
	binary := filepath.Join(t.TempDir(), "inga")
	build := exec.Command("go", "build", "-o", binary, ".")
	if output, err := build.CombinedOutput(); err != nil {
		t.Fatalf("build Inga: %v\n%s", err, output)
	}
	for _, test := range cases {
		t.Run(test.name, func(t *testing.T) {
			root := filepath.Join(fixtures, test.project)
			source, err := os.ReadFile(filepath.Join(root, test.path))
			if err != nil {
				t.Fatalf("read project fixture (initialize git submodules if needed): %v", err)
			}
			offset := strings.Index(string(source), test.changed)
			if offset < 0 {
				t.Fatalf("fixture declaration missing: %s", test.changed)
			}
			line := strings.Count(string(source[:offset]), "\n") + 1
			changedLine := strings.Split(string(source), "\n")[line-1]
			patch := fmt.Sprintf("diff --git a/%s b/%s\n--- a/%s\n+++ b/%s\n@@ -%d +%d @@\n-%s // previous revision\n+%s\n", test.path, test.path, test.path, test.path, line, line, changedLine, changedLine)
			output := t.TempDir()
			ctx, cancel := context.WithTimeout(context.Background(), 2*time.Minute)
			defer cancel()
			args := []string{"--root-path", root, "--inga-home", home, "--output-path", output, "--include", include, "--exclude", exclude}
			var input bytes.Buffer
			if test.cli {
				input.WriteString(patch)
			} else {
				args = append(args, "--mode", "server")
				params, err := json.Marshal(map[string]string{"diff": patch})
				if err != nil {
					t.Fatal(err)
				}
				protocol := server.NewProtocol(nil, &input)
				for _, message := range []server.Message{
					{JSONRPC: "2.0", ID: json.RawMessage("1"), Method: "initialize"},
					{JSONRPC: "2.0", Method: "inga/diffChanged", Params: params},
					{JSONRPC: "2.0", ID: json.RawMessage("2"), Method: "shutdown"},
					{JSONRPC: "2.0", Method: "exit"},
				} {
					if err := protocol.Write(message); err != nil {
						t.Fatal(err)
					}
				}
			}
			command := exec.CommandContext(ctx, binary, args...)
			command.Stdin = &input
			var stdout, stderr bytes.Buffer
			command.Stdout = &stdout
			command.Stderr = &stderr
			if err := command.Run(); err != nil {
				t.Fatalf("run Inga: %v\n%s\n%s", err, &stdout, &stderr)
			}
			if test.cli {
				var symbols []string
				if err := json.Unmarshal(stdout.Bytes(), &symbols); err != nil || len(symbols) == 0 {
					t.Fatalf("unexpected CLI response: %s (%v)", &stdout, err)
				}
			} else {
				response := server.NewProtocol(&stdout, nil)
				for i := 0; i < 2; i++ {
					message, err := response.Read()
					if err != nil {
						t.Fatal(err)
					}
					if message.Method == "window/logMessage" {
						t.Fatalf("server error: %s", message.Params)
					}
				}
			}
			data, err := os.ReadFile(filepath.Join(output, "report.json"))
			if err != nil {
				t.Fatal(err)
			}
			var got report.Report
			if err := json.Unmarshal(data, &got); err != nil {
				t.Fatal(err)
			}
			if got.Version != "0.2" {
				t.Fatalf("unexpected report version: %s", got.Version)
			}
			for _, group := range got.Results {
				for _, entry := range group {
					if entry.Type == "entrypoint" && entry.Entrypoint.Path == test.caller && entry.Entrypoint.Name == test.method && entry.Origin.Path == test.path {
						return
					}
				}
			}
			t.Fatalf("missing impact %s %s: %s", test.caller, test.method, data)
		})
	}
}
