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
	got := index.Callers("Service.run")
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
	got[0].Caller = "modified"
	if got := index.Callers("Service.run"); !reflect.DeepEqual(got, want) {
		t.Fatalf("caller mutated cached references: %#v", got)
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

func Test_ImpactTraversesIndirectCallersAndCycles(t *testing.T) {
	index := NewReferences()
	index.Replace("Service.java", []analyzer.Reference{
		{Caller: "Service.run", Target: "Repository.save"},
		{Caller: "Service.run", Target: "Controller.request"},
	})
	index.Replace("Controller.java", []analyzer.Reference{
		{Caller: "Controller.request", Target: "Service.run"},
		{Caller: "Controller.other", Target: "Unrelated.run"},
	})

	got := index.Impact([]string{"Repository.save", "Repository.save"})
	want := []string{"Controller.request", "Repository.save", "Service.run"}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}

	index.Replace("Controller.java", nil)
	got = index.Impact([]string{"Repository.save"})
	want = []string{"Repository.save", "Service.run"}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}
