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

func Test_ParseJavaVersion(t *testing.T) {
	for _, test := range []struct {
		output string
		want   int
	}{
		{`openjdk version "21.0.2" 2024-01-16 LTS`, 21},
		{`java version "17.0.8"`, 17},
		{"openjdk version \"17.0.6\"\nOpenJDK Runtime Environment JBR-17.0.6", 17},
		{`java version "1.8.0_442"`, 8},
		{`openjdk version "25.0.1"`, 25},
	} {
		got, err := parseJavaVersion(test.output)
		if err != nil || got != test.want {
			t.Errorf("%q: got %d, %v; want %d", test.output, got, err, test.want)
		}
	}
}
