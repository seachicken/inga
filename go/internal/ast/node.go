// Package ast represents the common structure emitted by Inga parsers.
package ast

import "encoding/json"

type Node struct {
	Type          string     `json:"type"`
	Name          string     `json:"name"`
	QualifiedName string     `json:"fqName"`
	PackageName   string     `json:"packageName"`
	Position      int        `json:"pos"`
	Start         int        `json:"startPos"`
	End           int        `json:"endPos"`
	Interfaces    []string   `json:"interfaces"`
	Children      []*Node    `json:"children"`
	TextOffset    int        `json:"textOffset"`
	TextRange     *TextRange `json:"textRange"`
}

type TextRange struct {
	Start int `json:"startOffset"`
	End   int `json:"endOffset"`
}

func Decode(data []byte) (*Node, error) {
	var root Node
	if err := json.Unmarshal(data, &root); err != nil {
		return nil, err
	}
	return &root, nil
}
