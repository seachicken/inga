// Package server implements Inga's language-server protocol.
package server

import (
	"bufio"
	"encoding/json"
	"fmt"
	"io"
	"strconv"
	"strings"
)

type Message struct {
	JSONRPC string          `json:"jsonrpc"`
	ID      json.RawMessage `json:"id,omitempty"`
	Method  string          `json:"method,omitempty"`
	Params  json.RawMessage `json:"params,omitempty"`
	Result  json.RawMessage `json:"result,omitempty"`
}

type Protocol struct {
	input  *bufio.Reader
	output io.Writer
}

func NewProtocol(input io.Reader, output io.Writer) *Protocol {
	return &Protocol{input: bufio.NewReader(input), output: output}
}

func (p *Protocol) Read() (Message, error) {
	var message Message
	length := -1
	for {
		line, err := p.input.ReadString('\n')
		if err != nil {
			return message, err
		}
		line = strings.TrimRight(line, "\r\n")
		if line == "" {
			break
		}
		name, value, ok := strings.Cut(line, ":")
		if !ok {
			return message, fmt.Errorf("invalid protocol header: %s", line)
		}
		if strings.EqualFold(name, "Content-Length") {
			length, err = strconv.Atoi(strings.TrimSpace(value))
			if err != nil || length < 0 || length > 64*1024*1024 {
				return message, fmt.Errorf("invalid content length: %s", value)
			}
		}
	}
	if length < 0 {
		return message, fmt.Errorf("missing Content-Length header")
	}
	content := make([]byte, length)
	if _, err := io.ReadFull(p.input, content); err != nil {
		return message, err
	}
	err := json.Unmarshal(content, &message)
	return message, err
}

func (p *Protocol) Write(message Message) error {
	content, err := json.Marshal(message)
	if err != nil {
		return err
	}
	_, err = fmt.Fprintf(p.output, "Content-Length: %d\r\n\r\n%s", len(content), content)
	return err
}
