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
