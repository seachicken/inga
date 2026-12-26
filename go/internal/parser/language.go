package parser

import (
	"context"
	"encoding/json"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"runtime"
	"strconv"
	"strings"

	"github.com/seachicken/inga/go/internal/source"
)

// StartLanguage starts the existing parser for the requested language.
// home is the Inga installation directory containing the parser JARs.
func StartLanguage(ctx context.Context, stderr io.Writer, home string, language source.Language) (*Process, error) {
	switch language {
	case source.Java:
		java := javaExecutable()
		version, err := javaVersion(ctx, java)
		if err != nil {
			return nil, err
		}
		jar, err := javaParserJar(home, version)
		if err != nil {
			return nil, err
		}
		var args []string
		if version >= 9 {
			args = []string{
				"--add-opens", "jdk.compiler/com.sun.tools.javac.code=ALL-UNNAMED",
				"--add-opens", "jdk.compiler/com.sun.tools.javac.tree=ALL-UNNAMED",
				"--add-opens", "jdk.compiler/com.sun.tools.javac.util=ALL-UNNAMED",
			}
		}
		return Start(ctx, stderr, java, append(args, "-jar", jar)...)
	case source.Kotlin:
		return Start(ctx, stderr, javaExecutable(), "-jar", filepath.Join(home, "libs", "ktparser.jar"))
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

// javaExecutable honors the configured JDK before falling back to PATH.
func javaExecutable() string {
	if home := os.Getenv("JAVA_HOME"); home != "" {
		name := "java"
		if runtime.GOOS == "windows" {
			name += ".exe"
		}
		return filepath.Join(home, "bin", name)
	}
	return "java"
}

var javaVersionPattern = regexp.MustCompile(`(?:java|openjdk) version "(?:1\.)?([0-9]+)`)

func javaVersion(ctx context.Context, executable string) (int, error) {
	output, err := exec.CommandContext(ctx, executable, "-version").CombinedOutput()
	if err != nil {
		return 0, fmt.Errorf("detect Java version: %w: %s", err, output)
	}
	return parseJavaVersion(string(output))
}

func parseJavaVersion(output string) (int, error) {
	match := javaVersionPattern.FindStringSubmatch(output)
	if len(match) != 2 {
		return 0, fmt.Errorf("unrecognized Java version: %s", output)
	}
	return strconv.Atoi(match[1])
}

func javaParserJar(home string, version int) (string, error) {
	var parserVersion int
	for _, candidate := range []int{8, 11, 17, 21} {
		if candidate <= version {
			parserVersion = candidate
		}
	}
	if parserVersion != 0 {
		path := filepath.Join(home, "libs", fmt.Sprintf("javaparser-%d.jar", parserVersion))
		if _, err := os.Stat(path); err == nil {
			return path, nil
		}
		if parserVersion == 21 {
			path = filepath.Join(home, "libs", "javaparser.jar")
			if _, err := os.Stat(path); err == nil {
				return path, nil
			}
		}
	}
	return "", fmt.Errorf("Java parser for JDK %d is missing from %s", version, filepath.Join(home, "libs"))
}
