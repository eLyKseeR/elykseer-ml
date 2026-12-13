package main

import (
	"context"
	"io"
	"os"
	"os/exec"
	"sync"
	"syscall"
	"time"
)

// proc is a running lxr_mount
type proc struct {
	done chan struct{} // closed when the process has ended
	out  *tail
	stop func(syscall.Signal)
}

// tail keeps the last bytes of the output of a process, for the error message
type tail struct {
	mu  sync.Mutex
	buf []byte
}

const tailMax = 2048

func (t *tail) Write(p []byte) (int, error) {
	t.mu.Lock()
	defer t.mu.Unlock()
	t.buf = append(t.buf, p...)
	if len(t.buf) > tailMax {
		t.buf = t.buf[len(t.buf)-tailMax:]
	}
	return len(p), nil
}

func (t *tail) String() string {
	t.mu.Lock()
	defer t.mu.Unlock()
	return string(t.buf)
}

type startFunc func(name string, args, env []string) (*proc, error)

func startProc(name string, args, env []string) (*proc, error) {
	cmd := exec.Command(name, args...)
	cmd.Env = append(os.Environ(), env...)
	p := &proc{done: make(chan struct{}), out: &tail{}}
	cmd.Stdout = io.MultiWriter(os.Stderr, p.out)
	cmd.Stderr = cmd.Stdout
	if err := cmd.Start(); err != nil {
		return nil, err
	}
	p.stop = func(s syscall.Signal) { _ = cmd.Process.Signal(s) }
	go func() { _ = cmd.Wait(); close(p.done) }()
	return p, nil
}

// the command that imports the keys runs to its end
type runFunc func(ctx context.Context, name string, args, env []string) ([]byte, error)

func runCmd(ctx context.Context, name string, args, env []string) ([]byte, error) {
	cmd := exec.CommandContext(ctx, name, args...)
	cmd.Env = append(os.Environ(), env...)
	return cmd.CombinedOutput()
}

// ended waits for the end of the process
func (p *proc) ended(d time.Duration) bool {
	select {
	case <-p.done:
		return true
	case <-time.After(d):
		return false
	}
}
