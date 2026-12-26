// Package position converts source line ranges to parser offsets.
package position

import (
	"fmt"
	"strings"
	"unicode/utf16"
)

// UTF16Range converts one-based inclusive source lines to UTF-16 offsets,
// using UTF-16 code units.
func UTF16Range(content string, start, end int) (int, int, error) {
	lines := strings.Split(content, "\n")
	if start < 1 || end < start || end > len(lines) {
		return 0, 0, fmt.Errorf("invalid line range %d-%d", start, end)
	}
	offset := 0
	first := 0
	for i, line := range lines[:end] {
		if i+1 == start {
			first = offset
		}
		if i+1 == end {
			line = strings.TrimSuffix(line, "\r")
			return first, offset + len(utf16.Encode([]rune(line))), nil
		}
		offset += len(utf16.Encode([]rune(line))) + 1
	}
	return 0, 0, fmt.Errorf("invalid line range")
}
