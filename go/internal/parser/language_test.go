package parser

import (
	"bytes"
	"fmt"
	"os"
	"path/filepath"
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

func Test_JavaParserJar(t *testing.T) {
	home := t.TempDir()
	libs := filepath.Join(home, "libs")
	if err := os.Mkdir(libs, 0755); err != nil {
		t.Fatal(err)
	}
	for _, version := range []int{8, 11, 17, 21} {
		name := fmt.Sprintf("javaparser-%d.jar", version)
		if err := os.WriteFile(filepath.Join(libs, name), nil, 0644); err != nil {
			t.Fatal(err)
		}
	}
	for _, version := range []int{8, 11, 17, 21} {
		got, err := javaParserJar(home, version)
		if err != nil {
			t.Fatal(err)
		}
		want := filepath.Join(libs, fmt.Sprintf("javaparser-%d.jar", version))
		if got != want {
			t.Fatalf("JDK %d: got %s; want %s", version, got, want)
		}
	}
}
