package diff

import (
	"reflect"
	"strings"
	"testing"
)

func Test_Parse(t *testing.T) {
	input := `diff --git a/a.java b/a.java
--- a/a.java
+++ b/a.java
@@ -2 +2,2 @@
-old
+new
+another
@@ -5,2 +6,0 @@
-deleted
-deleted
diff --git a/removed.java b/removed.java
--- a/removed.java
+++ /dev/null
@@ -1 +0,0 @@
-deleted
diff --git "a/a b.kt" "b/a b.kt"
--- "a/a b.kt"
+++ "b/a b.kt"
@@ -1 +1 @@
-old
+new`
	want := []Range{
		{Path: "a.java", Start: 2, End: 3},
		{Path: "a.java", Start: 6, End: 6},
		{Path: "a b.kt", Start: 1, End: 1},
	}
	got, err := Parse(strings.NewReader(input))
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}
