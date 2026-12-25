// Package diff extracts changed ranges from Git unified diffs.
package diff

import (
	"bufio"
	"fmt"
	"io"
	"regexp"
	"strconv"
	"strings"
)

// Range identifies a changed range in the destination file (one-based lines).
type Range struct {
	Path  string
	Start int
	End   int
}

var hunkHeader = regexp.MustCompile(`^@@ -[0-9]+(?:,[0-9]+)? \+([0-9]+)(?:,([0-9]+))? @@`)

// Parse returns destination ranges. A deletion-only hunk at a nonzero
// destination line retains its anchor, matching the legacy analyzer.
func Parse(input io.Reader) ([]Range, error) {
	reader := bufio.NewReader(input)
	var ranges []Range
	var path string
	inHunk := false
	for {
		line, readErr := reader.ReadString('\n')
		line = strings.TrimSuffix(strings.TrimSuffix(line, "\n"), "\r")
		switch {
		case strings.HasPrefix(line, "diff --git "):
			path = ""
			inHunk = false
		case !inHunk && strings.HasPrefix(line, "+++ "):
			rawPath := strings.TrimPrefix(line, "+++ ")
			if strings.HasPrefix(rawPath, "\"") {
				decoded, err := strconv.Unquote(rawPath)
				if err != nil {
					return nil, fmt.Errorf("decode destination path: %w", err)
				}
				rawPath = decoded
			}
			if rawPath == "/dev/null" {
				path = ""
			} else {
				path = strings.TrimPrefix(rawPath, "b/")
			}
		case strings.HasPrefix(line, "@@ "):
			inHunk = true
			match := hunkHeader.FindStringSubmatch(line)
			if match == nil {
				return nil, fmt.Errorf("invalid hunk header: %s", line)
			}
			start, err := strconv.Atoi(match[1])
			if err != nil {
				return nil, err
			}
			count := 1
			if match[2] != "" {
				count, err = strconv.Atoi(match[2])
				if err != nil {
					return nil, err
				}
			}
			if path != "" && start > 0 {
				end := start
				if count > 0 {
					end = start + count - 1
				}
				ranges = append(ranges, Range{Path: path, Start: start, End: end})
			}
		}

		if readErr == io.EOF {
			return ranges, nil
		}
		if readErr != nil {
			return nil, readErr
		}
	}
}
