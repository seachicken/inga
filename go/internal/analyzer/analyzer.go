// Package analyzer extracts symbols and references from language-specific ASTs.
package analyzer

type Symbol struct {
	ID            string
	Name          string
	Start         int
	End           int
	Position      int
	HTTPRoutes    []HTTPRoute
	MappingRanges []SourceRange
}

type Reference struct {
	Caller   string
	Target   string
	Position int
}

type Analysis struct {
	Symbols    []Symbol
	References []Reference
	HTTPCalls  []HTTPCall
}

// HTTPRoute describes a statically resolved HTTP endpoint.
type HTTPRoute struct {
	Method string `json:"method"`
	Path   string `json:"path"`
}

type SourceRange struct{ Start, End int }

// HTTPCall is a statically identified request from a source symbol.
type HTTPCall struct {
	Caller   string
	Route    HTTPRoute
	Host     string
	Port     string
	URL      string
	Position int
}
