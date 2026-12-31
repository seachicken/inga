package analyzer

import (
	"reflect"
	"testing"

	"github.com/seachicken/inga/go/internal/ast"
)

func Test_KotlinExtractsFunctionsAndCalls(t *testing.T) {
	root, err := ast.Decode([]byte(`{
		"type":"kotlin.FILE","packageName":"demo","children":[
			{"type":"FUN","name":"helper","fqName":"demo.helper","textOffset":17,"textRange":{"startOffset":13,"endOffset":29}},
			{"type":"CLASS","name":"Service","children":[{"type":"CLASS_BODY","children":[
				{"type":"FUN","name":"run","fqName":"demo.Service.run","textOffset":40,"textRange":{"startOffset":36,"endOffset":60},"children":[
					{"type":"CALL_EXPRESSION","textOffset":50,"children":[{"type":"REFERENCE_EXPRESSION","name":"helper"}]}
				]},
				{"type":"FUN","name":"handle","fqName":"demo.Service.handle","textOffset":70,"textRange":{"startOffset":66,"endOffset":90},"children":[
					{"type":"CALL_EXPRESSION","textOffset":80,"children":[{"type":"REFERENCE_EXPRESSION","name":"run"}]}
				]}
			]}]}
		]
	}`))
	if err != nil {
		t.Fatal(err)
	}
	got := Kotlin(root)
	want := Analysis{
		Symbols: []Symbol{
			{ID: "demo.helper", Name: "helper", Start: 13, End: 29, Position: 17},
			{ID: "demo.Service.run", Name: "run", Start: 36, End: 60, Position: 40},
			{ID: "demo.Service.handle", Name: "handle", Start: 66, End: 90, Position: 70},
		},
		References: []Reference{
			{Caller: "demo.Service.run", Target: "demo.helper", Position: 50},
			{Caller: "demo.Service.handle", Target: "demo.Service.run", Position: 80},
		},
	}
	if !reflect.DeepEqual(got.Analysis, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_KotlinResolvesTypedReceiverAndImports(t *testing.T) {
	root, err := ast.Decode([]byte(`{
		"type":"kotlin.FILE","packageName":"demo","children":[
			{"type":"IMPORT_LIST","children":[{"type":"IMPORT_DIRECTIVE","fqName":"other.Service as S"},{"type":"IMPORT_DIRECTIVE","fqName":"other.helper"}]},
			{"type":"FUN","name":"handle","fqName":"demo.handle","textRange":{"startOffset":0,"endOffset":100},"children":[
				{"type":"VALUE_PARAMETER_LIST","children":[{"type":"VALUE_PARAMETER","name":"service","children":[{"type":"TYPE_REFERENCE","children":[{"type":"USER_TYPE","children":[{"type":"REFERENCE_EXPRESSION","name":"S"}]}]}]}]},
				{"type":"BLOCK","children":[
					{"type":"CALL_EXPRESSION","textOffset":20,"children":[{"type":"REFERENCE_EXPRESSION","name":"helper"}]},
					{"type":"DOT_QUALIFIED_EXPRESSION","children":[{"type":"REFERENCE_EXPRESSION","name":"service"},{"type":"CALL_EXPRESSION","textOffset":30,"children":[{"type":"REFERENCE_EXPRESSION","name":"run"},{"type":"VALUE_ARGUMENT_LIST","children":[{"type":"VALUE_ARGUMENT"}]}]}]}
				]}
			]}
		]
	}`))
	if err != nil {
		t.Fatal(err)
	}
	want := []Reference{
		{Caller: "demo.handle-1", Target: "other.helper", Position: 20},
		{Caller: "demo.handle-1", Target: "other.Service.run-1", Position: 30},
	}
	if got := Kotlin(root).References; !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_KotlinExtractsClassHierarchy(t *testing.T) {
	root, err := ast.Decode([]byte(`{"type":"kotlin.FILE","packageName":"demo","children":[
		{"type":"CLASS","name":"Child","children":[
			{"type":"SUPER_TYPE_LIST","children":[
				{"type":"SUPER_TYPE_CALL_ENTRY","children":[{"type":"CONSTRUCTOR_CALLEE","children":[{"type":"TYPE_REFERENCE","children":[{"type":"USER_TYPE","children":[{"type":"REFERENCE_EXPRESSION","name":"Base"}]}]}]}]},
				{"type":"SUPER_TYPE_ENTRY","children":[{"type":"TYPE_REFERENCE","children":[{"type":"USER_TYPE","children":[{"type":"REFERENCE_EXPRESSION","name":"Runner"}]}]}]}
			]},
			{"type":"CLASS_BODY","children":[{"type":"FUN","name":"run","fqName":"demo.Child.run","textRange":{"startOffset":20,"endOffset":40},"children":[{"type":"MODIFIER_LIST","children":[{"type":"override"}]}]}]}
		]}
	]}`))
	if err != nil {
		t.Fatal(err)
	}
	want := []KotlinClass{{ID: "demo.Child", Parents: []string{"demo.Base", "demo.Runner"}, Methods: []string{"run"}, Overrides: []string{"run"}}}
	if got := Kotlin(root).Classes; !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_KotlinHierarchyResolvesInheritedMethods(t *testing.T) {
	analyses := map[string]KotlinAnalysis{
		"Base.kt":   {Classes: []KotlinClass{{ID: "Base", Methods: []string{"work"}}}},
		"Runner.kt": {Classes: []KotlinClass{{ID: "Runner", Methods: []string{"run"}}}},
		"Child.kt": {Classes: []KotlinClass{{ID: "Child", Parents: []string{"Base", "Runner"}, Methods: []string{"run"}, Overrides: []string{"run"}}}, Calls: []KotlinCall{
			{Owner: "Child", Caller: "Child.run", Signature: "work", Position: 12},
			{Owner: "Child", Caller: "Child.run", Signature: "run", Position: 13},
		}},
	}
	got := KotlinHierarchy(analyses)
	want := []Reference{{Caller: "Runner.run", Target: "Child.run"}, {Caller: "Child.run", Target: "Base.work", Position: 12}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("got %#v; want %#v", got, want)
	}
}

func Test_KotlinResolvesCallsFromAnonymousObjectMethods(t *testing.T) {
	root, err := ast.Decode([]byte(`{"type":"kotlin.FILE","packageName":"demo","children":[
		{"type":"CLASS","name":"Factory","children":[{"type":"CLASS_BODY","children":[
			{"type":"FUN","name":"gitDiff","fqName":"demo.Factory.gitDiff","textRange":{"startOffset":0,"endOffset":15}},
			{"type":"FUN","name":"create","fqName":"demo.Factory.create","textRange":{"startOffset":20,"endOffset":200},"children":[
				{"type":"OBJECT_LITERAL","children":[{"type":"OBJECT_DECLARATION","textOffset":30,"children":[{"type":"CLASS_BODY","children":[
					{"type":"FUN","name":"changed","textOffset":40,"textRange":{"startOffset":40,"endOffset":85},"children":[
						{"type":"LAMBDA_EXPRESSION","children":[{"type":"CALL_EXPRESSION","textOffset":50,"children":[{"type":"REFERENCE_EXPRESSION","name":"gitDiff"}]}]},
						{"type":"CALL_EXPRESSION","textOffset":70,"children":[{"type":"REFERENCE_EXPRESSION","name":"local"}]}
					]},
					{"type":"FUN","name":"local","textOffset":90,"textRange":{"startOffset":90,"endOffset":99}}
				]}]}]},
				{"type":"OBJECT_LITERAL","children":[{"type":"OBJECT_DECLARATION","textOffset":100,"children":[{"type":"CLASS_BODY","children":[
					{"type":"FUN","name":"changed","textOffset":110,"textRange":{"startOffset":110,"endOffset":150},"children":[
						{"type":"CALL_EXPRESSION","textOffset":130,"children":[{"type":"REFERENCE_EXPRESSION","name":"gitDiff"}]}
					]}
				]}]}]}
			]}
		]}]}
	]}`))
	if err != nil {
		t.Fatal(err)
	}
	got := Kotlin(root)
	want := []Reference{
		{Caller: "demo.Factory.create", Target: "demo.Factory.create.<object@30>.changed", Position: 40},
		{Caller: "demo.Factory.create", Target: "demo.Factory.create.<object@30>.local", Position: 90},
		{Caller: "demo.Factory.create", Target: "demo.Factory.create.<object@100>.changed", Position: 110},
		{Caller: "demo.Factory.create.<object@30>.changed", Target: "demo.Factory.gitDiff", Position: 50},
		{Caller: "demo.Factory.create.<object@30>.changed", Target: "demo.Factory.create.<object@30>.local", Position: 70},
		{Caller: "demo.Factory.create.<object@100>.changed", Target: "demo.Factory.gitDiff", Position: 130},
	}
	if !reflect.DeepEqual(got.References, want) {
		t.Fatalf("got %#v; want %#v", got.References, want)
	}
	if len(got.Symbols) != 5 {
		t.Fatalf("expected distinct object methods, got %#v", got.Symbols)
	}
}
