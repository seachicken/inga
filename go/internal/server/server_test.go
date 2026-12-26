package server

import (
	"bytes"
	"encoding/json"
	"testing"
)

func Test_ServerLifecycle(t *testing.T) {
	var input, output bytes.Buffer
	client := NewProtocol(&output, &input)
	for _, request := range []Message{
		{JSONRPC: "2.0", ID: json.RawMessage("1"), Method: "initialize"},
		{JSONRPC: "2.0", ID: json.RawMessage("2"), Method: "inga/getModulePaths"},
		{JSONRPC: "2.0", ID: json.RawMessage("3"), Method: "shutdown"},
		{JSONRPC: "2.0", Method: "exit"},
	} {
		if err := client.Write(request); err != nil {
			t.Fatal(err)
		}
	}
	if err := New(&input, &output).Run(); err != nil {
		t.Fatal(err)
	}
	for _, expected := range []string{
		`{"capabilities":{"textDocumentSync":{"openClose":false,"change":2,"save":false}}}`,
		`{"modulePaths":[]}`,
		`null`,
	} {
		response, err := client.Read()
		if err != nil {
			t.Fatal(err)
		}
		if string(response.Result) != expected {
			t.Fatalf("got %s; want %s", response.Result, expected)
		}
	}
}
