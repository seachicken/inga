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
	OnConfigUpdate    func(json.RawMessage) (json.RawMessage, error)
	OnConfigUpdated   func()
	OnModulePaths     func() ([]string, error)
	OnDiffChanged     func(string, string) error
	OnDocumentChanged func(string, int) error
	OnCursorChanged   func(string, int, int) error
}

func New(input io.Reader, output io.Writer) *Server {
	return &Server{
		protocol: NewProtocol(input, output),
		config:   json.RawMessage(`{"servers":[]}`),
	}
}

func (s *Server) SetConfig(config json.RawMessage) { s.config = config }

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
	case "inga/cursorChanged":
		var params struct {
			TextDocument struct {
				URI string `json:"uri"`
			} `json:"textDocument"`
			Position struct {
				Line      int `json:"line"`
				Character int `json:"character"`
			} `json:"position"`
		}
		if err := json.Unmarshal(message.Params, &params); err != nil {
			return err
		}
		if s.OnCursorChanged != nil && params.TextDocument.URI != "" && params.Position.Line >= 0 && params.Position.Character >= 0 {
			return s.OnCursorChanged(params.TextDocument.URI, params.Position.Line+1, params.Position.Character)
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
		if s.OnModulePaths != nil {
			paths, err := s.OnModulePaths()
			if err != nil {
				return err
			}
			result, err = json.Marshal(struct {
				ModulePaths []string `json:"modulePaths"`
			}{paths})
			if err != nil {
				return err
			}
		}
	case "inga/getConfig":
		result = s.config
	case "inga/updateConfig":
		if len(message.Params) != 0 && string(message.Params) != "null" {
			if s.OnConfigUpdate != nil {
				updated, err := s.OnConfigUpdate(message.Params)
				if err != nil {
					return err
				}
				s.config = updated
			} else {
				s.config = message.Params
			}
		}
		result = s.config
	default:
		return nil
	}
	if len(message.ID) == 0 {
		return nil
	}
	if err := s.protocol.Write(Message{JSONRPC: "2.0", ID: message.ID, Result: result}); err != nil {
		return err
	}
	if message.Method == "inga/updateConfig" && len(message.Params) != 0 && string(message.Params) != "null" && s.OnConfigUpdated != nil {
		s.OnConfigUpdated()
	}
	return nil
}
