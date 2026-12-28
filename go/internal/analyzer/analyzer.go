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
	Field         bool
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

// PreferChangedFields drops a containing declaration when the edit is fully
// within one or more of its changed fields. Edits to the type header or other
// declarations continue to select the enclosing symbol conservatively.
func PreferChangedFields(symbols []Symbol, changed []string, start, end int) []string {
	selected := make(map[string]bool, len(changed))
	for _, id := range changed {
		selected[id] = true
	}
	covered := make(map[string]bool)
	for _, outer := range symbols {
		if outer.Field || !selected[outer.ID] {
			continue
		}
		first, last := end, start
		for _, member := range symbols {
			if !member.Field || !selected[member.ID] || member.ID == outer.ID {
				continue
			}
			if outer.Start <= member.Start && member.End <= outer.End && (outer.Start < member.Start || member.End < outer.End) {
				first = min(first, member.Start)
				last = max(last, member.End)
			}
		}
		if first <= start && end <= last && first < last {
			covered[outer.ID] = true
		}
	}
	var result []string
	for _, id := range changed {
		if !covered[id] {
			result = append(result, id)
		}
	}
	return result
}
