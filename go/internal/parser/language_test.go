package parser

import (
	"bytes"
	"strings"
	"testing"

	"github.com/seachicken/inga/go/internal/source"
)

func Test_ParseFile(t *testing.T) {
	var input bytes.Buffer
	process := &Process{Client: NewClient(&input, strings.NewReader("{}\n{}\n"))}
	if _, err := process.ParseFile(source.Java, "/src/App.java", []string{"/libs/one.jar", "/libs/two.jar"}); err != nil {
		t.Fatal(err)
	}
	if _, err := process.ParseFile(source.Kotlin, "/src/App.kt", nil); err != nil {
		t.Fatal(err)
	}
	want := "/src/App.java --analyze /libs/one.jar:/libs/two.jar\n/src/App.kt\n"
	if input.String() != want {
		t.Fatalf("got %q; want %q", input.String(), want)
	}
}
