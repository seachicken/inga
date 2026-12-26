package server

import (
	"encoding/json"
	"errors"
	"io"
)

type Server struct {
	protocol          *Protocol
	config            json.RawMessage
	OnInitialize      func() error
	OnDiffChanged     func(string, string) error
	OnDocumentChanged func(string, int) error
}

func New(input io.Reader, output io.Writer) *Server {
	return &Server{
		protocol: NewProtocol(input, output),
		config:   json.RawMessage(`{"servers":[]}`),
	}
}

func (s *Server) Run() error {
	for {
		message, err := s.protocol.Read()
		if errors.Is(err, io.EOF) {
			return nil
		}
		if err != nil {
			return err
		}
		if message.Method == "exit" {
			return nil
		}
		if err := s.handle(message); err != nil {
			if len(message.ID) != 0 {
				return err
			}
			params, marshalErr := json.Marshal(struct {
				Type    int    `json:"type"`
				Message string `json:"message"`
			}{Type: 1, Message: err.Error()})
			if marshalErr != nil {
				return marshalErr
			}
			if err := s.protocol.Write(Message{JSONRPC: "2.0", Method: "window/logMessage", Params: params}); err != nil {
				return err
			}
		}
	}
}

func (s *Server) handle(message Message) error {
	var result json.RawMessage
	switch message.Method {
	case "initialize":
		if s.OnInitialize != nil {
			if err := s.OnInitialize(); err != nil {
				return err
			}
		}
		result = json.RawMessage(`{"capabilities":{"textDocumentSync":{"openClose":false,"change":2,"save":false}}}`)
	case "inga/diffChanged":
		var params struct {
			Diff string `json:"diff"`
			URI  string `json:"uri"`
		}
		if err := json.Unmarshal(message.Params, &params); err != nil {
			return err
		}
		if s.OnDiffChanged != nil {
			return s.OnDiffChanged(params.Diff, params.URI)
		}
		return nil
	case "textDocument/didChange":
		var params struct {
			TextDocument struct {
				URI string `json:"uri"`
			} `json:"textDocument"`
			ContentChanges []struct {
				Range *struct {
					Start struct {
						Line int `json:"line"`
					} `json:"start"`
				} `json:"range"`
			} `json:"contentChanges"`
		}
		if err := json.Unmarshal(message.Params, &params); err != nil {
			return err
		}
		if s.OnDocumentChanged != nil && len(params.ContentChanges) > 0 {
			change := params.ContentChanges[len(params.ContentChanges)-1]
			if change.Range != nil {
				return s.OnDocumentChanged(params.TextDocument.URI, change.Range.Start.Line+1)
			}
		}
		return nil
	case "shutdown":
		result = json.RawMessage(`null`)
	case "inga/getModulePaths":
		result = json.RawMessage(`{"modulePaths":[]}`)
	case "inga/getConfig":
		result = s.config
	case "inga/updateConfig":
		if len(message.Params) != 0 && string(message.Params) != "null" {
			s.config = message.Params
		}
		result = s.config
	default:
		return nil
	}
	if len(message.ID) == 0 {
		return nil
	}
	return s.protocol.Write(Message{JSONRPC: "2.0", ID: message.ID, Result: result})
}
