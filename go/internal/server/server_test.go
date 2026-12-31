package server

import (
	"bytes"
	"encoding/json"
	"errors"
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

func Test_ServerContinuesAfterAnalysisFailure(t *testing.T) {
	var input, output bytes.Buffer
	client := NewProtocol(&output, &input)
	for _, message := range []Message{
		{JSONRPC: "2.0", Method: "inga/diffChanged", Params: json.RawMessage(`{"diff":"broken"}`)},
		{JSONRPC: "2.0", Method: "inga/diffChanged", Params: json.RawMessage(`{"diff":"valid"}`)},
		{JSONRPC: "2.0", ID: json.RawMessage("1"), Method: "shutdown"},
		{JSONRPC: "2.0", Method: "exit"},
	} {
		if err := client.Write(message); err != nil {
			t.Fatal(err)
		}
	}
	service := New(&input, &output)
	calls := 0
	service.OnDiffChanged = func(diff, _ string) error {
		calls++
		if diff == "broken" {
			return errors.New("analysis failed")
		}
		return nil
	}
	if err := service.Run(); err != nil {
		t.Fatal(err)
	}
	if calls != 2 {
		t.Fatalf("processed %d changes; want 2", calls)
	}
	log, err := client.Read()
	if err != nil || log.Method != "window/logMessage" {
		t.Fatalf("unexpected log: %+v, %v", log, err)
	}
	response, err := client.Read()
	if err != nil || string(response.Result) != "null" {
		t.Fatalf("unexpected shutdown: %+v, %v", response, err)
	}
}

func Test_ServerServiceConfig(t *testing.T) {
	var input, output bytes.Buffer
	client := NewProtocol(&output, &input)
	initial := json.RawMessage(`{"servers":[]}`)
	updated := json.RawMessage(`{"servers":[{"path":"orders","clients":[{"path":"client"}]}]}`)
	for _, message := range []Message{
		{JSONRPC: "2.0", ID: json.RawMessage("1"), Method: "inga/getConfig"},
		{JSONRPC: "2.0", ID: json.RawMessage("2"), Method: "inga/updateConfig", Params: updated},
		{JSONRPC: "2.0", ID: json.RawMessage("3"), Method: "inga/getConfig"},
		{JSONRPC: "2.0", ID: json.RawMessage("4"), Method: "inga/getModulePaths"},
		{JSONRPC: "2.0", Method: "exit"},
	} {
		if err := client.Write(message); err != nil {
			t.Fatal(err)
		}
	}
	service := New(&input, &output)
	service.SetConfig(initial)
	called := false
	service.OnConfigUpdate = func(raw json.RawMessage) (json.RawMessage, error) { called = true; return raw, nil }
	service.OnModulePaths = func() ([]string, error) { return []string{"client", "orders"}, nil }
	if err := service.Run(); err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{string(initial), string(updated), string(updated), `{"modulePaths":["client","orders"]}`} {
		response, err := client.Read()
		if err != nil || string(response.Result) != want {
			t.Fatalf("got %v %v; want %s", response, err, want)
		}
	}
	if !called {
		t.Fatal("configuration was not applied")
	}
}

func Test_CursorChanged(t *testing.T) {
	var input, output bytes.Buffer
	client := NewProtocol(&output, &input)
	message := Message{JSONRPC: "2.0", Method: "inga/cursorChanged", Params: json.RawMessage(`{"textDocument":{"uri":"file:///project/main.go"},"position":{"line":7,"character":3}}`)}
	if err := client.Write(message); err != nil {
		t.Fatal(err)
	}
	service := New(&input, &output)
	calls := 0
	service.OnCursorChanged = func(uri string, line, character int) error {
		calls++
		if uri != "file:///project/main.go" || line != 8 || character != 3 {
			t.Fatalf("unexpected cursor: %s line %d character %d", uri, line, character)
		}
		return nil
	}
	service.OnDiffChanged = func(_, _ string) error {
		t.Fatal("cursor movement should not run analysis")
		return nil
	}
	if err := service.Run(); err != nil {
		t.Fatal(err)
	}
	if calls != 1 {
		t.Fatalf("got %d cursor notifications; want 1", calls)
	}
}
