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
	Symbols          []Symbol
	References       []Reference
	HTTPCalls        []HTTPCall
	SpringHTTPGroups []SpringHTTPGroup
}

// HTTPRoute describes a statically resolved HTTP endpoint.
type HTTPRoute struct {
	Method string `json:"method"`
	Path   string `json:"path"`
}

type SourceRange struct{ Start, End int }

// HTTPCall is a statically identified request from a source symbol.
type HTTPCall struct {
	ExchangeType string
	Caller       string
	Route        HTTPRoute
	Host         string
	Port         string
	URL          string
	Position     int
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

// SymbolRanges returns the primary and additional source declaration ranges.
func SymbolRanges(symbol Symbol) []SourceRange {
	return append([]SourceRange{{Start: symbol.Start, End: symbol.End}}, symbol.MappingRanges...)
}

// ChangedSymbols prefers a nested declaration when it covers the
// affected range. An edit spanning a scope and its children can still affect
// the containing declaration as a whole.
func ChangedSymbols(symbols []Symbol, start, end int) []string {
	type match struct {
		id   string
		span SourceRange
	}
	var matches []match
	for _, symbol := range symbols {
		for _, span := range SymbolRanges(symbol) {
			if (span.Start < end && start < span.End) || (start == end && span.Start <= start && start < span.End) {
				matches = append(matches, match{symbol.ID, span})
			}
		}
	}
	var result []string
	seen := make(map[string]bool)
	for _, candidate := range matches {
		covered := false
		for _, other := range matches {
			if other.id == candidate.id || other.span.End-other.span.Start >= candidate.span.End-candidate.span.Start {
				continue
			}
			if candidate.span.Start <= other.span.Start && other.span.End <= candidate.span.End &&
				other.span.Start <= max(start, candidate.span.Start) && min(end, candidate.span.End) <= other.span.End {
				covered = true
				break
			}
		}
		if !covered && !seen[candidate.id] {
			seen[candidate.id] = true
			result = append(result, candidate.id)
		}
	}
	return PreferChangedFields(symbols, result, start, end)
}
