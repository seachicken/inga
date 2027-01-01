//go:build integration

package index

import (
	"context"
	"encoding/json"
	"io"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/seachicken/inga/go/internal/parser"
	"github.com/seachicken/inga/go/internal/source"
)

func Test_IntegrationJVMKotlinFixtureImpact(t *testing.T) {
	home := os.Getenv("INGA_HOME")
	if home == "" {
		home, _ = filepath.Abs("../../..")
	}
	if _, err := os.Stat(filepath.Join(home, "libs", "ktparser.jar")); err != nil {
		t.Skip("Kotlin parser jar unavailable")
	}
	root, err := filepath.Abs("../../../test/fixtures/general/src/main/kotlin")
	if err != nil {
		t.Fatal(err)
	}
	process, err := parser.StartLanguage(context.Background(), io.Discard, home, source.Kotlin)
	if err != nil {
		t.Fatal(err)
	}
	defer process.Close()
	workspace := NewWorkspace(root)
	err = filepath.WalkDir(root, func(path string, entry os.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if entry.IsDir() || filepath.Ext(path) != ".kt" {
			return nil
		}
		relative, err := filepath.Rel(root, path)
		if err != nil {
			return err
		}
		return workspace.Update(relative, func(path string) (json.RawMessage, error) { return process.ParseFile(source.Kotlin, path, nil) })
	})
	if err != nil {
		t.Fatal(err)
	}
	for _, test := range []struct{ file, declaration, caller string }{
		{"CompanionMethodHelper.kt", "fun method()", "pkt1.CompanionMethodReference.method"},
		{"FqMethodHelper.kt", "fun method()", "pkt1.FqMethodReference.method"},
		{"ObjectCallHelper.kt", "fun method()", "pkt1.ObjectCallReference.callMethodChain"},
		{"ObjectCallHelper.kt", "fun methodWithHigherOrderFunctions", "pkt1.ObjectCallReference.callMethodChainWithNullableAndHigherOrderFunctions"},
		{"PrimaryConstructorHelper.kt", "class PrimaryConstructorHelper", "pkt1.PrimaryConstructorReference.method"},
	} {
		t.Run(test.caller, func(t *testing.T) {
			path := filepath.Join("pkt1", test.file)
			content, err := os.ReadFile(filepath.Join(root, path))
			if err != nil {
				t.Fatal(err)
			}
			start := strings.Index(string(content), test.declaration)
			if start < 0 {
				t.Fatal("missing fixture declaration")
			}
			got := workspace.Impact(path, start, start+len(test.declaration))
			if !slices.Contains(got, test.caller) {
				t.Fatalf("missing %s in %v", test.caller, got)
			}
		})
	}
}
