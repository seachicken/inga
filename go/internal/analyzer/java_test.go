package analyzer

import (
	"reflect"
	"testing"

	"github.com/seachicken/inga/go/internal/ast"
)

func Test_JavaExtractsMethodsAndCalls(t *testing.T) {
	root, err := ast.Decode([]byte(`{
		"type":"CLASS",
		"children":[
			{"type":"METHOD","name":"App","fqName":"demo.App.App","startPos":0,"endPos":-1},
			{"type":"METHOD","name":"run","fqName":"demo.App.run","pos":12,"startPos":10,"endPos":90,
				"children":[
					{"type":"METHOD_INVOCATION","pos":30,"startPos":30,"endPos":42,"children":[
						{"type":"MEMBER_SELECT","fqName":"demo.Service.execute"}
					]},
					{"type":"NEW_CLASS","fqName":"demo.Service.Service","pos":50,"startPos":50,"endPos":65}
				]}
		]
	}`))
	if err != nil {
		t.Fatal(err)
	}
	got := Java(root)
	want := Analysis{
		Symbols: []Symbol{{ID: "demo.App.run", Name: "run", Start: 10, End: 90, Position: 12}},
		References: []Reference{
			{Caller: "demo.App.run", Target: "demo.Service.execute", Position: 30},
			{Caller: "demo.App.run", Target: "demo.Service.Service", Position: 50},
		},
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_JavaExtractsFieldsAndQualifiedReferences(t *testing.T) {
	root, err := ast.Decode([]byte(`{
		"type":"COMPILATION_UNIT", "children":[
			{"type":"PACKAGE", "packageName":"demo"},
			{"type":"CLASS", "name":"Sample", "children":[
				{"type":"VARIABLE", "name":"value", "fqName":"INT", "pos":40, "startPos":29, "endPos":48},
				{"type":"METHOD", "name":"get", "fqName":"demo.Sample.get", "startPos":50, "endPos":100, "children":[
					{"type":"VARIABLE", "name":"local", "fqName":"INT", "startPos":60, "endPos":75},
					{"type":"MEMBER_SELECT", "name":"value", "fqName":"demo.Sample.value", "pos":85, "startPos":80, "endPos":90}
				]}
			]}
		]
	}`))
	if err != nil {
		t.Fatal(err)
	}
	got := Java(root)
	if len(got.Symbols) != 2 || got.Symbols[0].ID != "demo.Sample.value" {
		t.Fatalf("unexpected symbols: %#v", got.Symbols)
	}
	want := []Reference{{Caller: "demo.Sample.get", Target: "demo.Sample.value", Position: 85}}
	if !reflect.DeepEqual(got.References, want) {
		t.Fatalf("got %#v; want %#v", got.References, want)
	}
}

func Test_JavaResolvesUnqualifiedMethodCalls(t *testing.T) {
	root, err := ast.Decode([]byte(`{
		"type":"CLASS", "name":"Sample", "children":[
			{"type":"METHOD", "name":"get", "fqName":"demo.Sample.get", "startPos":10, "endPos":30},
			{"type":"METHOD", "name":"get", "fqName":"demo.Sample.get-INT", "startPos":31, "endPos":50},
			{"type":"METHOD", "name":"caller", "fqName":"demo.Sample.caller", "startPos":51, "endPos":90, "children":[
				{"type":"METHOD_INVOCATION", "pos":70, "startPos":67, "endPos":72, "children":[{"type":"IDENTIFIER", "name":"get"}]},
				{"type":"METHOD_INVOCATION", "pos":80, "startPos":76, "endPos":82, "children":[{"type":"IDENTIFIER", "name":"unknown"}]}
			]}
		]
	}`))
	if err != nil {
		t.Fatal(err)
	}
	want := []Reference{
		{Caller: "demo.Sample.caller", Target: "demo.Sample.get", Position: 70},
	}
	if got := Java(root).References; !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_JavaOverloadsUsesArgumentTypes(t *testing.T) {
	candidates := []string{"demo.Sample.get", "demo.Sample.get-INT", "demo.Sample.get-java.lang.String"}
	for _, test := range []struct {
		arguments []*ast.Node
		want      []string
	}{
		{nil, candidates[:1]},
		{[]*ast.Node{{Type: "INT_LITERAL"}}, candidates[1:2]},
		{[]*ast.Node{{Type: "STRING_LITERAL"}}, candidates[2:]},
		{[]*ast.Node{{Type: "IDENTIFIER"}}, candidates[1:]},
	} {
		if got := javaOverloads(candidates, test.arguments); !reflect.DeepEqual(got, test.want) {
			t.Errorf("arguments %#v: got %v; want %v", test.arguments, got, test.want)
		}
	}
}
