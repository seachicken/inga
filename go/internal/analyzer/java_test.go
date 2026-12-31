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
	if !reflect.DeepEqual(got.Analysis, want) {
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

func Test_JavaExtractsClassHierarchy(t *testing.T) {
	root, err := ast.Decode([]byte(`{"type":"COMPILATION_UNIT","children":[
		{"type":"PACKAGE","packageName":"demo"},
		{"type":"IMPORT","fqName":"example.Base"},
		{"type":"CLASS","name":"Child","children":[
			{"type":"IDENTIFIER","name":"Base"},
			{"type":"METHOD","name":"run","fqName":"demo.Child.run","startPos":10,"endPos":40},
			{"type":"METHOD","name":"hidden","fqName":"demo.Child.hidden","startPos":50,"endPos":60,"children":[{"type":"MODIFIERS","name":"PRIVATE"}]},
			{"type":"METHOD","name":"staticMethod","fqName":"demo.Child.staticMethod","startPos":61,"endPos":70,"children":[{"type":"MODIFIERS","name":"STATIC"}]}
		]}
	]}`))
	if err != nil {
		t.Fatal(err)
	}
	want := []JavaClass{{ID: "demo.Child", Parent: "example.Base", Methods: []string{"demo.Child.run"}}}
	if got := Java(root).Classes; !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_JavaHierarchyResolvesOverrides(t *testing.T) {
	analyses := map[string]JavaAnalysis{
		"Base.java":      {Classes: []JavaClass{{ID: "Base", Methods: []string{"Base.run", "Base.run-INT"}}}},
		"Middle.java":    {Classes: []JavaClass{{ID: "Middle", Parent: "Base"}}},
		"Child.java":     {Classes: []JavaClass{{ID: "Child", Parent: "Middle", Methods: []string{"Child.run-INT", "Child.run-java.lang.String"}}}},
		"Unrelated.java": {Classes: []JavaClass{{ID: "Unrelated", Methods: []string{"Unrelated.run-INT"}}}},
	}
	want := []Reference{{Caller: "Base.run-INT", Target: "Child.run-INT"}}
	if got := JavaHierarchy(analyses); !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_JavaHierarchyResolvesInheritedCalls(t *testing.T) {
	analyses := map[string]JavaAnalysis{
		"Base.java":   {Classes: []JavaClass{{ID: "Base", Methods: []string{"Base.work-INT", "Base.work-java.lang.String"}}}},
		"Middle.java": {Classes: []JavaClass{{ID: "Middle", Parent: "Base"}}},
		"Child.java": {Classes: []JavaClass{{ID: "Child", Parent: "Middle"}}, Calls: []JavaCall{
			{Owner: "Child", Caller: "Child.handle", Name: "work", Arguments: []*ast.Node{{Type: "INT_LITERAL"}}, Position: 15},
			{Owner: "Child", Caller: "Child.handle", Name: "unknown", Position: 20},
		}},
	}
	want := []Reference{{Caller: "Child.handle", Target: "Base.work-INT", Position: 15}}
	if got := JavaHierarchy(analyses); !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_JavaHierarchyResolvesImplementedInterfaces(t *testing.T) {
	analyses := map[string]JavaAnalysis{
		"Service.java": {Classes: []JavaClass{{ID: "Service", Methods: []string{"Service.run-INT", "Service.run-java.lang.String"}}}},
		"Child.java":   {Classes: []JavaClass{{ID: "Child", Interfaces: []string{"Service"}}}},
		"Other.java":   {Classes: []JavaClass{{ID: "Other", Methods: []string{"Other.run-INT"}}}},
		"Impl.java":    {Classes: []JavaClass{{ID: "Impl", Interfaces: []string{"Child", "Other"}, Methods: []string{"Impl.run-INT"}}}},
		"Caller.java":  {Calls: []JavaCall{{Owner: "Child", Caller: "Caller.handle", Name: "run", Arguments: []*ast.Node{{Type: "INT_LITERAL"}}, Position: 10}}},
	}
	want := map[Reference]bool{
		{Caller: "Service.run-INT", Target: "Impl.run-INT"}:                true,
		{Caller: "Other.run-INT", Target: "Impl.run-INT"}:                  true,
		{Caller: "Caller.handle", Target: "Service.run-INT", Position: 10}: true,
	}
	got := JavaHierarchy(analyses)
	if len(got) != len(want) {
		t.Fatalf("got %v, want %v", got, want)
	}
	for _, ref := range got {
		if !want[ref] {
			t.Errorf("unexpected reference: %+v", ref)
		}
	}
}

func Test_JavaLambdaCallsUseArgumentTypes(t *testing.T) {
	root, err := ast.Decode([]byte(`{"type":"COMPILATION_UNIT","children":[
  {"type":"PACKAGE","packageName":"demo"},
  {"type":"CLASS","name":"Caller","children":[
   {"type":"VARIABLE","name":"value","fqName":"INT"},
   {"type":"METHOD","name":"handle","fqName":"demo.Caller.handle","children":[
    {"type":"LAMBDA_EXPRESSION","children":[
     {"type":"VARIABLE","name":"value","fqName":"java.lang.String"},
     {"type":"METHOD_INVOCATION","pos":10,"children":[{"type":"MEMBER_SELECT","name":"run","fqName":"<any>.run","children":[{"type":"NEW_CLASS","name":"Service"}]},{"type":"IDENTIFIER","name":"value"}]}
    ]},
    {"type":"METHOD_INVOCATION","pos":20,"children":[{"type":"MEMBER_SELECT","name":"run","fqName":"<any>.run","children":[{"type":"NEW_CLASS","name":"Service"}]},{"type":"IDENTIFIER","name":"value"}]}
   ]}
  ]}
 ]}`))
	if err != nil {
		t.Fatal(err)
	}
	analyses := map[string]JavaAnalysis{
		"Caller.java":  Java(root),
		"Service.java": {Classes: []JavaClass{{ID: "demo.Service", Methods: []string{"demo.Service.run-INT", "demo.Service.run-java.lang.String"}}}},
	}
	want := []Reference{{Caller: "demo.Caller.handle", Target: "demo.Service.run-java.lang.String", Position: 10}, {Caller: "demo.Caller.handle", Target: "demo.Service.run-INT", Position: 20}}
	if got := JavaHierarchy(analyses); !reflect.DeepEqual(got, want) {
		t.Fatalf("got %v; want %v", got, want)
	}
}

func Test_JavaMemberReferenceResolvesOnlyReceiverMethods(t *testing.T) {
	root, err := ast.Decode([]byte(`{"type":"COMPILATION_UNIT","children":[
  {"type":"PACKAGE","packageName":"demo"},
  {"type":"IMPORT","fqName":"service.Item"},
  {"type":"CLASS","name":"Caller","children":[
   {"type":"METHOD","name":"handle","fqName":"demo.Caller.handle","children":[
    {"type":"MEMBER_REFERENCE","name":"get","children":[{"type":"IDENTIFIER","name":"Item"}],"pos":12},
    {"type":"MEMBER_REFERENCE","name":"Item","children":[{"type":"IDENTIFIER","name":"Item"}],"pos":22},
    {"type":"MEMBER_REFERENCE","name":"get","fqName":"service.Item.get-INT","children":[{"type":"IDENTIFIER","name":"Item"}],"pos":32}
   ]}
  ]}
 ]}`))
	if err != nil {
		t.Fatal(err)
	}
	analyses := map[string]JavaAnalysis{
		"Caller.java": Java(root),
		"Item.java":   {Classes: []JavaClass{{ID: "service.Item"}}, DeclaredMethods: []string{"service.Item.get", "service.Item.get-INT", "service.Item.Item-java.lang.String"}},
		"Other.java":  {Classes: []JavaClass{{ID: "demo.Other"}}, DeclaredMethods: []string{"demo.Other.get"}},
	}
	want := []Reference{{Caller: "demo.Caller.handle", Target: "service.Item.get", Position: 12}, {Caller: "demo.Caller.handle", Target: "service.Item.get-INT", Position: 12}, {Caller: "demo.Caller.handle", Target: "service.Item.Item-java.lang.String", Position: 22}}
	if got := JavaHierarchy(analyses); !reflect.DeepEqual(got, want) {
		t.Fatalf("got %v; want %v", got, want)
	}
}

func Test_JavaAnonymousCallbacksReferenceEnclosingMethods(t *testing.T) {
	root, err := ast.Decode([]byte(`{"type":"COMPILATION_UNIT","children":[
		{"type":"CLASS","name":"Factory","fqName":"demo.Factory","children":[
			{"type":"METHOD","name":"changed","fqName":"demo.Factory.changed","startPos":10,"endPos":20},
			{"type":"METHOD","name":"create","fqName":"demo.Factory.create","startPos":30,"endPos":90,"children":[
				{"type":"NEW_CLASS","startPos":40,"endPos":85,"children":[{"type":"CLASS","name":"","fqName":"demo.Factory$1","pos":42,"children":[
					{"type":"METHOD","name":"run","fqName":"demo.Factory$1.run","startPos":50,"endPos":80,"children":[
						{"type":"METHOD_INVOCATION","pos":60,"children":[{"type":"IDENTIFIER","name":"changed","fqName":"demo.Factory.changed"}]}
					]}
				]}]}
			]}
		]}
	]}`))
	if err != nil {
		t.Fatal(err)
	}
	got := Java(root)
	want := []Reference{
		{Caller: "demo.Factory.create", Target: "demo.Factory$1.run", Position: 42},
		{Caller: "demo.Factory$1.run", Target: "demo.Factory.changed", Position: 60},
	}
	if !reflect.DeepEqual(got.References, want) {
		t.Fatalf("got %#v; want %#v", got.References, want)
	}
	if len(got.Symbols) != 3 || got.Symbols[2].ID != "demo.Factory$1.run" {
		t.Fatalf("missing anonymous method: %#v", got.Symbols)
	}
}
