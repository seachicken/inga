package parser

import (
	"bufio"
	"context"
	"encoding/json"
	"fmt"
	"io"
	"net/textproto"
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
)

// TypeScriptPosition uses the TypeScript compiler's one-based UTF-16 coordinates.
type TypeScriptPosition struct {
	Line   int `json:"line"`
	Offset int `json:"offset"`
}

type TypeScriptSpan struct {
	Start TypeScriptPosition `json:"start"`
	End   TypeScriptPosition `json:"end"`
}

type TypeScriptNavigation struct {
	Text       string                 `json:"text"`
	Kind       string                 `json:"kind"`
	Spans      []TypeScriptSpan       `json:"spans"`
	NameSpan   *TypeScriptSpan        `json:"nameSpan"`
	ChildItems []TypeScriptNavigation `json:"childItems"`
}

type TypeScriptReference struct {
	File         string             `json:"file"`
	Start        TypeScriptPosition `json:"start"`
	IsDefinition bool               `json:"isDefinition"`
}

// TypeScriptServer owns a language-service process for the analyzed workspace.
// Unlike the AST parsers, tsserver uses newline-delimited requests and framed
// responses which may be interleaved with diagnostic and project events.
type TypeScriptServer struct {
	command *exec.Cmd
	input   io.WriteCloser
	client  *typeScriptClient
}

func StartTypeScriptServer(ctx context.Context, root string, stderr io.Writer) (*TypeScriptServer, error) {
	executable, args := typeScriptTool(root, "tsserver")
	command := exec.CommandContext(ctx, executable, append(args, "--disableAutomaticTypingAcquisition", "--useInferredProjectPerProjectRoot")...)
	command.Dir = root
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
		return nil, fmt.Errorf("start tsserver: %w", err)
	}
	return &TypeScriptServer{command: command, input: input, client: newTypeScriptClient(input, output)}, nil
}

// StartTypeScriptParser uses the project's installation when available, falling
// back to the bundled or global parser used by the CLI.
func StartTypeScriptParser(ctx context.Context, root string, stderr io.Writer) (*Process, error) {
	executable, args := typeScriptTool(root, "tsparser")
	return Start(ctx, stderr, executable, args...)
}

func typeScriptTool(root, name string) (string, []string) {
	script := filepath.Join("typescript", "lib", "tsserver.js")
	if name == "tsparser" {
		script = filepath.Join("@seachicken", "tsparser", "bin", "tsparser")
	}
	directories := []string{root}
	if executable, err := exec.LookPath(name); err == nil {
		// npm on Windows provides command shims alongside node_modules; using
		// the actual script also avoids shell quoting for project paths.
		directories = append(directories, filepath.Dir(executable))
	}
	for _, directory := range directories {
		path := filepath.Join(directory, "node_modules", script)
		if info, err := os.Stat(path); err == nil && !info.IsDir() {
			return "node", []string{path}
		}
	}
	return name, nil
}

func (s *TypeScriptServer) Close() {
	s.input.Close()
	s.command.Process.Kill()
	s.command.Wait()
}

// OpenFiles registers the workspace files together so tsserver can assign
// their projects and perform project cleanup once for the batch.
func (s *TypeScriptServer) OpenFiles(files []string, root string) error {
	type openFile struct {
		File            string `json:"file"`
		ProjectRootPath string `json:"projectRootPath"`
	}
	openFiles := make([]openFile, 0, len(files))
	for _, file := range files {
		openFiles = append(openFiles, openFile{File: file, ProjectRootPath: root})
	}
	var result bool
	return s.client.request("updateOpen", struct {
		OpenFiles []openFile `json:"openFiles"`
	}{OpenFiles: openFiles}, &result)
}

func (s *TypeScriptServer) Navigation(file string) (TypeScriptNavigation, error) {
	var tree TypeScriptNavigation
	err := s.client.request("navtree", map[string]string{"file": file}, &tree)
	return tree, err
}

func (s *TypeScriptServer) References(file string, pos TypeScriptPosition) ([]TypeScriptReference, error) {
	var result struct {
		Refs []TypeScriptReference `json:"refs"`
	}
	err := s.client.request("references", struct {
		File string `json:"file"`
		TypeScriptPosition
	}{file, pos}, &result)
	return result.Refs, err
}

type typeScriptClient struct {
	input  io.Writer
	output *bufio.Reader
	seq    int
}

func newTypeScriptClient(input io.Writer, output io.Reader) *typeScriptClient {
	return &typeScriptClient{input: input, output: bufio.NewReader(output)}
}

func (c *typeScriptClient) send(command string, arguments any) (int, error) {
	c.seq++
	request := struct {
		Seq       int    `json:"seq"`
		Type      string `json:"type"`
		Command   string `json:"command"`
		Arguments any    `json:"arguments"`
	}{c.seq, "request", command, arguments}
	if err := json.NewEncoder(c.input).Encode(request); err != nil {
		return 0, fmt.Errorf("send tsserver %s: %w", command, err)
	}
	return c.seq, nil
}

func (c *typeScriptClient) request(command string, arguments any, result any) error {
	seq, err := c.send(command, arguments)
	if err != nil {
		return err
	}
	for {
		header, err := textproto.NewReader(c.output).ReadMIMEHeader()
		if err != nil {
			return fmt.Errorf("read tsserver header: %w", err)
		}
		length, err := strconv.Atoi(header.Get("Content-Length"))
		if err != nil || length < 0 || length > 64*1024*1024 {
			return fmt.Errorf("invalid tsserver Content-Length: %q", header.Get("Content-Length"))
		}
		data := make([]byte, length)
		if _, err := io.ReadFull(c.output, data); err != nil {
			return fmt.Errorf("read tsserver response: %w", err)
		}
		var response struct {
			Type       string          `json:"type"`
			RequestSeq int             `json:"request_seq"`
			Success    bool            `json:"success"`
			Message    string          `json:"message"`
			Body       json.RawMessage `json:"body"`
		}
		if err := json.Unmarshal(data, &response); err != nil {
			return fmt.Errorf("decode tsserver response: %w", err)
		}
		if response.Type != "response" || response.RequestSeq != seq {
			continue
		}
		if !response.Success {
			if command == "references" && response.Message == "No content available." {
				return nil
			}
			return fmt.Errorf("tsserver %s: %s", command, response.Message)
		}
		if len(response.Body) == 0 {
			return nil
		}
		return json.Unmarshal(response.Body, result)
	}
}
