package position

import "testing"

func Test_UTF16Range(t *testing.T) {
	start, end, err := UTF16Range("a😀\r\nsecond\nthird", 2, 3)
	if err != nil {
		t.Fatal(err)
	}
	if start != 5 || end != 17 {
		t.Fatalf("got %d-%d; want 5-17", start, end)
	}
}

func Test_UTF16TrimmedRange(t *testing.T) {
	content := "first😀\n  const x = '😀';  \n"
	start, end, err := UTF16TrimmedRange(content, 2, 2)
	if err != nil {
		t.Fatal(err)
	}
	// The first emoji uses two UTF-16 code units, as does the string literal.
	if start != 10 || end != 25 {
		t.Fatalf("got %d..%d, want 10..25", start, end)
	}
}

func Test_LineColumn(t *testing.T) {
	content := "a😀あ\r\n次"
	for _, test := range []struct {
		name                 string
		offset, line, column int
		utf16                bool
	}{
		{name: "UTF16AfterEmoji", offset: 3, line: 1, column: 4, utf16: true},
		{name: "UTF16NextLine", offset: 6, line: 2, column: 1, utf16: true},
		{name: "ByteAfterEmoji", offset: 5, line: 1, column: 6},
		{name: "ByteNextLine", offset: 10, line: 2, column: 1},
	} {
		t.Run(test.name, func(t *testing.T) {
			line, column := LineColumn(content, test.offset, test.utf16)
			if line != test.line || column != test.column {
				t.Fatalf("got %d:%d; want %d:%d", line, column, test.line, test.column)
			}
		})
	}
}

func Test_CursorOffsetUTF16AndIndentation(t *testing.T) {
	const content = "a😀\n  f😀()  \n"
	for _, test := range []struct {
		character, want int
		utf16           bool
	}{
		{0, 6, true}, // first non-whitespace character on the second line
		{5, 9, true}, // after the second emoji
		{5, 13, false},
	} {
		got, err := CursorOffset(content, 2, test.character, test.utf16)
		if err != nil || got != test.want {
			t.Fatalf("cursor offset got %d, %v; want %d", got, err, test.want)
		}
	}
}
