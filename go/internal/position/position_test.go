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
