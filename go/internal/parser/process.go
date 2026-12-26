package parser

import (
	"context"
	"fmt"
	"io"
	"os/exec"
	"sync"
)

// Process owns a running parser and its protocol client.
type Process struct {
	*Client
	command   *exec.Cmd
	input     io.WriteCloser
	closeOnce sync.Once
	closeErr  error
}

// Start launches an existing parser with stderr directed to the supplied writer.
// The context controls the lifetime of the parser process.
func Start(ctx context.Context, stderr io.Writer, executable string, args ...string) (*Process, error) {
	command := exec.CommandContext(ctx, executable, args...)
	command.Stderr = stderr

	input, err := command.StdinPipe()
	if err != nil {
		return nil, err
	}
	output, err := command.StdoutPipe()
	if err != nil {
		input.Close()
		return nil, err
	}
	if err := command.Start(); err != nil {
		input.Close()
		output.Close()
		return nil, fmt.Errorf("start parser: %w", err)
	}

	return &Process{
		Client:  NewClient(input, output),
		command: command,
		input:   input,
	}, nil
}

// Close terminates the parser and releases its resources.
func (p *Process) Close() error {
	p.closeOnce.Do(func() {
		p.input.Close()
		killErr := p.command.Process.Kill()
		waitErr := p.command.Wait()
		if killErr == nil {
			return
		}
		p.closeErr = waitErr
	})
	return p.closeErr
}
