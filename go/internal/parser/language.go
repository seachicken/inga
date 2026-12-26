package parser

import (
	"context"
	"encoding/json"
	"fmt"
	"io"
	"path/filepath"
	"strings"

	"github.com/seachicken/inga/go/internal/source"
)

// StartLanguage starts the existing parser for the requested language.
// home is the Inga installation directory containing the parser JARs.
func StartLanguage(ctx context.Context, stderr io.Writer, home string, language source.Language) (*Process, error) {
	switch language {
	case source.Java:
		return Start(ctx, stderr, "java",
			"--add-opens", "jdk.compiler/com.sun.tools.javac.code=ALL-UNNAMED",
			"--add-opens", "jdk.compiler/com.sun.tools.javac.tree=ALL-UNNAMED",
			"--add-opens", "jdk.compiler/com.sun.tools.javac.util=ALL-UNNAMED",
			"-jar", filepath.Join(home, "libs", "javaparser.jar"))
	case source.Kotlin:
		return Start(ctx, stderr, "java", "-jar", filepath.Join(home, "libs", "ktparser.jar"))
	case source.TypeScript:
		return Start(ctx, stderr, "tsparser")
	default:
		return nil, fmt.Errorf("unsupported language: %s", language)
	}
}

// ParseFile sends the language-specific request. Java additionally receives
// the classpath resolved for the file's project.
func (p *Process) ParseFile(language source.Language, path string, classpath []string) (json.RawMessage, error) {
	if language == source.Java {
		path += " --analyze " + strings.Join(classpath, string(filepath.ListSeparator))
	}
	return p.Parse(path)
}
