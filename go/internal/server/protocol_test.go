package server

import (
	"bytes"
	"encoding/json"
	"testing"
)

func Test_ProtocolRoundTrip(t *testing.T) {
	var stream bytes.Buffer
	protocol := NewProtocol(&stream, &stream)
	message := Message{
		JSONRPC: "2.0", ID: json.RawMessage("123"), Method: "inga/diffChanged",
		Params: json.RawMessage(`{"diff":"café"}`),
	}
	for range 2 {
		if err := protocol.Write(message); err != nil {
			t.Fatal(err)
		}
	}
	for range 2 {
		got, err := protocol.Read()
		if err != nil {
			t.Fatal(err)
		}
		if got.Method != message.Method || string(got.ID) != string(message.ID) || string(got.Params) != string(message.Params) {
			t.Fatalf("unexpected message: %#v", got)
		}
	}
}
