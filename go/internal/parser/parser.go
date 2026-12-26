// Package parser implements the protocol used by Inga's existing AST parsers.
package parser

import (
	"bufio"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"strings"
	"sync"
)

// Client exchanges newline-delimited requests and JSON responses with a parser.
// Requests are serialized because the protocol has no request IDs.
type Client struct {
	mu     sync.Mutex
	input  io.Writer
	output *bufio.Reader
	failed error
}

func NewClient(input io.Writer, output io.Reader) *Client {
	return &Client{input: input, output: bufio.NewReader(output)}
}

// Parse sends a file path or parser-specific command and returns its AST.
func (c *Client) Parse(command string) (json.RawMessage, error) {
	if command == "" || strings.ContainsAny(command, "\r\n") {
		return nil, errors.New("invalid parser command")
	}

	c.mu.Lock()
	defer c.mu.Unlock()
	if c.failed != nil {
		return nil, c.failed
	}

	if _, err := io.WriteString(c.input, command+"\n"); err != nil {
		c.failed = fmt.Errorf("send parser request: %w", err)
		return nil, c.failed
	}

	line, err := c.output.ReadBytes('\n')
	if err != nil {
		c.failed = fmt.Errorf("read parser response: %w", err)
		return nil, c.failed
	}
	if !json.Valid(line) {
		return nil, errors.New("invalid JSON from parser")
	}

	return json.RawMessage(line), nil
}
