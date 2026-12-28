package analyzer

import (
	"encoding/json"
	"reflect"
	"testing"
)

func Test_TypeScriptSelectsNestedDeclarationWithinEdit(t *testing.T) {
	symbols := []Symbol{
		{ID: "outer", Start: 0, End: 100},
		{ID: "first", Start: 10, End: 30},
		{ID: "second", Start: 50, End: 70},
	}
	for _, test := range []struct {
		start, end int
		want       []string
	}{
		{15, 20, []string{"first"}},
		{35, 40, []string{"outer"}},
		{15, 60, []string{"outer", "first", "second"}},
	} {
		if got := TypeScriptChangedSymbols(symbols, test.start, test.end); !reflect.DeepEqual(got, test.want) {
			t.Errorf("%d:%d got %v want %v", test.start, test.end, got, test.want)
		}
	}
}

func Test_TypeScriptFindsNestedJSXEntrypoint(t *testing.T) {
	file := newTypeScriptFile("src/App.tsx", string(make([]byte, 80)))
	file.declarations = append(file.declarations, typeScriptDeclaration{Symbol: Symbol{ID: "App", Start: 0, End: 80}, kind: "function"})
	data := json.RawMessage(`{"statements":[{"kindName":"JsxElement","start":10,"end":70,"openingElement":{"tagName":{"escapedText":"div","start":11}},"children":[{"kindName":"JsxSelfClosingElement","start":25,"end":55,"tagName":{"escapedText":"input","start":26}}]}]}`)
	if err := file.addSyntaxDeclarations(data); err != nil {
		t.Fatal(err)
	}
	if got := file.declarationsAt(36); !reflect.DeepEqual(got, []string{typeScriptID(file.path, "input", 26)}) {
		t.Fatalf("unexpected JSX entrypoint: %v", got)
	}
}
