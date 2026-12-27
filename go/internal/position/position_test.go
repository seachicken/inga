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
