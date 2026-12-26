// Package analyzer extracts symbols and references from language-specific ASTs.
package analyzer

type Symbol struct {
	ID       string
	Name     string
	Start    int
	End      int
	Position int
}

type Reference struct {
	Caller   string
	Target   string
	Position int
}

type Analysis struct {
	Symbols    []Symbol
	References []Reference
}
