package parser

import (
	"bytes"
	"encoding/json"
	"fmt"
	"strings"
	"testing"
)

func Test_TypeScriptClientMatchesResponsesAndIgnoresEvents(t *testing.T) {
	var input, output bytes.Buffer
	for _, body := range []string{
		`{"type":"event","event":"projectLoadingStart","body":{}}`,
		`{"type":"response","request_seq":1,"success":true}`,
		`{"type":"response","request_seq":2,"success":true,"body":{"refs":[{"file":"other.ts","start":{"line":2,"offset":4},"isDefinition":false}]}}`,
	} {
		fmt.Fprintf(&output, "Content-Length: %d\r\n\r\n%s\n", len(body)+1, body)
	}
	client := newTypeScriptClient(&input, &output)
	if _, err := client.send("open", map[string]string{"file": "value.ts"}); err != nil {
		t.Fatal(err)
	}
	var result struct {
		Refs []TypeScriptReference `json:"refs"`
	}
	if err := client.request("references", map[string]string{"file": "value.ts"}, &result); err != nil {
		t.Fatal(err)
	}
	if len(result.Refs) != 1 || result.Refs[0].File != "other.ts" || result.Refs[0].Start != (TypeScriptPosition{Line: 2, Offset: 4}) {
		t.Fatalf("unexpected references: %+v", result.Refs)
	}
	lines := strings.Split(strings.TrimSpace(input.String()), "\n")
	if len(lines) != 2 {
		t.Fatalf("requests: %s", &input)
	}
	var request map[string]any
	if err := json.Unmarshal([]byte(lines[1]), &request); err != nil || request["command"] != "references" || request["seq"] != float64(2) {
		t.Fatalf("unexpected request: %s", lines[1])
	}
}

func Test_TypeScriptOpenFilesBatchesProjectFiles(t *testing.T) {
	var input, output bytes.Buffer
	body := `{"type":"response","request_seq":1,"success":true,"body":true}`
	fmt.Fprintf(&output, "Content-Length: %d\r\n\r\n%s\n", len(body)+1, body)
	server := &TypeScriptServer{client: newTypeScriptClient(&input, &output)}
	if err := server.OpenFiles([]string{"/workspace/a.ts", "/workspace/b.tsx"}, "/workspace"); err != nil {
		t.Fatal(err)
	}
	var request struct {
		Command   string `json:"command"`
		Arguments struct {
			OpenFiles []struct {
				File            string `json:"file"`
				ProjectRootPath string `json:"projectRootPath"`
			} `json:"openFiles"`
		} `json:"arguments"`
	}
	if err := json.Unmarshal(input.Bytes(), &request); err != nil {
		t.Fatal(err)
	}
	files := request.Arguments.OpenFiles
	if request.Command != "updateOpen" || len(files) != 2 || files[0].File != "/workspace/a.ts" || files[1].File != "/workspace/b.tsx" || files[0].ProjectRootPath != "/workspace" || files[1].ProjectRootPath != "/workspace" {
		t.Fatalf("unexpected batched request: %s", input.String())
	}
}
