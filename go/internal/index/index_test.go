package index

import (
	"testing"
)

func Test_ReplaceAndRemove(t *testing.T) {
	index := New()
	index.Replace("A.java", []byte(`{"type":"old"}`))
	index.Replace("B.kt", []byte(`{"type":"other"}`))
	index.Replace("A.java", []byte(`{"type":"new"}`))

	got, ok := index.Get("A.java")
	if !ok || string(got) != `{"type":"new"}` {
		t.Fatalf("unexpected AST: %s", got)
	}
	index.Remove("A.java")
	if _, ok := index.Get("A.java"); ok {
		t.Fatal("deleted file is still indexed")
	}
	if _, ok := index.Get("B.kt"); !ok {
		t.Fatal("unrelated file was removed")
	}
}
