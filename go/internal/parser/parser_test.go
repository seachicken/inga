package parser

import (
	"bytes"
	"strings"
	"testing"
)

func Test_ParseCommands(t *testing.T) {
	var input bytes.Buffer
	client := NewClient(&input, strings.NewReader("{\"type\":\"first\"}\n{\"type\":\"second\"}\n"))

	for _, command := range []string{"/project/first.kt", "/project/second.kt"} {
		response, err := client.Parse(command)
		if err != nil {
			t.Fatal(err)
		}
		if len(response) == 0 {
			t.Fatal("empty AST response")
		}
	}
	want := "/project/first.kt\n/project/second.kt\n"
	if input.String() != want {
		t.Fatalf("got %q; want %q", input.String(), want)
	}
}

func Test_ParseInvalidResponse(t *testing.T) {
	client := NewClient(&bytes.Buffer{}, strings.NewReader("bad JSON\n{}\n"))
	if _, err := client.Parse("file.kt"); err == nil {
		t.Fatal("expected invalid response error")
	}
	if _, err := client.Parse("file.kt"); err != nil {
		t.Fatal(err)
	}
}

func Test_ParseClosedStream(t *testing.T) {
	var input bytes.Buffer
	client := NewClient(&input, strings.NewReader(""))
	if _, err := client.Parse("file.kt"); err == nil {
		t.Fatal("expected end-of-stream error")
	}
	if _, err := client.Parse("other.kt"); err == nil {
		t.Fatal("expected unusable stream error")
	}
	if input.String() != "file.kt\n" {
		t.Fatal("sent a request after the stream failed")
	}
}
