// Package position converts source line ranges to parser offsets.
package position

import (
	"fmt"
	"strings"
	"unicode"
	"unicode/utf16"
	"unicode/utf8"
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
			return first, offset + utf16Length(line), nil
		}
		offset += utf16Length(line) + 1
	}
	return 0, 0, fmt.Errorf("invalid line range")
}

func utf16Length(content string) int {
	length := 0
	for _, character := range content {
		length += utf16.RuneLen(character)
	}
	return length
}

// UTF16TrimmedRange removes the surrounding whitespace of a changed line range
// so nested TypeScript declarations can be selected without their outer scopes.
func UTF16TrimmedRange(content string, start, end int) (int, int, error) {
	first, last, err := UTF16Range(content, start, end)
	if err != nil {
		return 0, 0, err
	}
	units := utf16.Encode([]rune(content))
	left, right := first, last
	for left < right && unicode.IsSpace(rune(units[left])) {
		left++
	}
	for right > left && unicode.IsSpace(rune(units[right-1])) {
		right--
	}
	if left == right {
		return first, last, nil
	}
	return left, right, nil
}

// ByteRange converts one-based source lines to byte offsets.
func ByteRange(content string, start, end int) (int, int, error) {
	lines := strings.Split(content, "\n")
	if start < 1 || end < start || end > len(lines) {
		return 0, 0, fmt.Errorf("invalid line range %d-%d", start, end)
	}
	first := 0
	for _, line := range lines[:start-1] {
		first += len(line) + 1
	}
	last := first
	for _, line := range lines[start-1 : end-1] {
		last += len(line) + 1
	}
	last += len(strings.TrimSuffix(lines[end-1], "\r"))
	return first, last, nil
}

// ByteTrimmedRange removes surrounding whitespace while keeping byte offsets.
func ByteTrimmedRange(content string, start, end int) (int, int, error) {
	first, last, err := ByteRange(content, start, end)
	if err != nil {
		return 0, 0, err
	}
	raw := content[first:last]
	trimmed := strings.TrimSpace(raw)
	if trimmed == "" {
		return first, last, nil
	}
	left := first + len(raw) - len(strings.TrimLeftFunc(raw, unicode.IsSpace))
	return left, left + len(trimmed), nil
}

// CursorOffset converts an LSP UTF-16 character and one-based line to a parser
// offset. Leading indentation on a declaration line refers to that declaration.
func CursorOffset(content string, line, character int, utf16Offsets bool) (int, error) {
	first, last, err := ByteRange(content, line, line)
	if err != nil || character < 0 {
		return 0, fmt.Errorf("invalid cursor position %d:%d", line, character)
	}
	text := content[first:last]
	indent := text[:len(text)-len(strings.TrimLeftFunc(text, unicode.IsSpace))]
	if len(indent) < len(text) {
		code := strings.TrimRightFunc(text, unicode.IsSpace)
		lastRune, _ := utf8.DecodeLastRuneInString(code)
		character = min(max(character, utf16Length(indent)), utf16Length(code)-utf16.RuneLen(lastRune))
	}
	columnBytes, columnUnits := 0, 0
	for _, runeValue := range text {
		width := utf16.RuneLen(runeValue)
		if columnUnits+width > character {
			break
		}
		columnUnits += width
		columnBytes += utf8.RuneLen(runeValue)
	}
	if utf16Offsets {
		return utf16Length(content[:first]) + columnUnits, nil
	}
	return first + columnBytes, nil
}

// LineColumn converts a parser offset to one-based source coordinates.
func LineColumn(content string, offset int, utf16Offsets bool) (int, int) {
	line, column := 1, 1
	for _, character := range content {
		if offset <= 0 {
			break
		}
		width := utf8.RuneLen(character)
		if utf16Offsets {
			width = utf16.RuneLen(character)
		}
		offset -= width
		if character == '\n' {
			line++
			column = 1
		} else {
			column += width
		}
	}
	return line, column
}
