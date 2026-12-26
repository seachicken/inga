package index

import (
	"reflect"
	"testing"

	"github.com/seachicken/inga/go/internal/analyzer"
)

func Test_ReplaceReferences(t *testing.T) {
	index := NewReferences()
	index.Replace("A.java", []analyzer.Reference{
		{Caller: "A.first", Target: "Service.run", Position: 10},
		{Caller: "A.second", Target: "Service.run", Position: 20},
	})
	index.Replace("B.java", []analyzer.Reference{
		{Caller: "B.first", Target: "Service.run", Position: 30},
	})

	want := []CallSite{
		{Path: "A.java", Caller: "A.first", Position: 10},
		{Path: "A.java", Caller: "A.second", Position: 20},
		{Path: "B.java", Caller: "B.first", Position: 30},
	}
	if got := index.Callers("Service.run"); !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}

	index.Replace("A.java", []analyzer.Reference{{Caller: "A.first", Target: "Service.stop", Position: 10}})
	if got := index.Callers("Service.run"); !reflect.DeepEqual(got, want[2:]) {
		t.Fatalf("stale or missing references: %#v", got)
	}
	index.Replace("B.java", nil)
	if got := index.Callers("Service.run"); len(got) > 0 {
		t.Fatalf("deleted references remain: %#v", got)
	}
}
