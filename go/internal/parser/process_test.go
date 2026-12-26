package parser

import (
	"context"
	"io"
	"strings"
	"testing"
)

func Test_StartProcess(t *testing.T) {
	process, err := Start(context.Background(), io.Discard, "cat")
	if err != nil {
		t.Fatal(err)
	}
	defer process.Close()

	response, err := process.Parse(`{"type":"source"}`)
	if err != nil {
		t.Fatal(err)
	}
	if strings.TrimSpace(string(response)) != `{"type":"source"}` {
		t.Fatalf("unexpected response: %s", response)
	}
}
