package main

import (
	"bytes"
	"fmt"
	"os"
	"os/signal"
	"path/filepath"
	"slices"
	"strings"
	"sync"
	"syscall"
	"time"

	"github.com/creack/pty"
	"golang.org/x/term"
)

// sshOptions is the variable that nix reads its ssh options from, so
// that our ssh and the one of nix reach a machine the same way.
const sshOptions = "NIX_SSHOPTS"

var forwardAgent = []string{"-A"}

func ssh(target string, remote ...string) []string {
	return sshWith(nil, target, remote...)
}

func sshWith(options []string, target string, remote ...string) []string {
	argv := append([]string{"ssh"}, strings.Fields(os.Getenv(sshOptions))...)
	argv = append(argv, options...)

	return append(append(argv, target), remote...)
}

// shareConnections makes every later ssh and nix of this process share
// one connection per machine, which lives in the returned directory.
func shareConnections() (string, error) {
	dir, err := os.MkdirTemp("", "ship-ssh")
	if err != nil {
		return "", err
	}
	shared := "-o ControlMaster=auto -o ControlPersist=10m -o ControlPath=" + filepath.Join(dir, "%C")

	return dir, os.Setenv(sshOptions, strings.TrimSpace(os.Getenv(sshOptions)+" "+shared))
}

// connecting opens the connections to the machines, all at once, so that
// one that does not answer holds up nobody. Each ssh runs on a terminal
// of its own. So it can start while something else draws on the real
// one, and what it says or asks is kept until attach hands the real
// terminal to one ssh after the other. A key that wants a PIN then asks
// for one machine at a time.
type connecting struct {
	sessions []*sshSession

	mu sync.Mutex
	// answering is the session that gets the keys of the user.
	answering *sshSession
	reading   bool
	restore   func()
}

// sshSession is one ssh on its terminal.
type sshSession struct {
	machine  string
	terminal *os.File
	// failed is set once done is closed.
	failed bool
	done   chan struct{}
	// drained is closed when all that ssh wrote has been taken.
	drained chan struct{}

	mu       sync.Mutex
	held     bytes.Buffer
	attached bool
}

// connect starts to open the connections. A shared connection only
// forwards the agent to a command that asks for it, and only if it was
// opened to allow that, which forwarding names the machines for.
func connect(machines, forwarding []string) (*connecting, error) {
	c := &connecting{}
	for _, machine := range machines {
		var options []string
		if slices.Contains(forwarding, machine) {
			options = forwardAgent
		}
		session, err := startSSH(machine, sshWith(options, machine, "true"))
		if err != nil {
			return nil, err
		}
		c.sessions = append(c.sessions, session)
	}

	return c, nil
}

func startSSH(machine string, argv []string) (*sshSession, error) {
	terminal, sshTerminal, err := pty.Open()
	if err != nil {
		return nil, err
	}
	s := &sshSession{
		machine: machine, terminal: terminal,
		done: make(chan struct{}), drained: make(chan struct{}),
	}
	cmd := command(argv[0], argv[1:]...)
	cmd.Stdin, cmd.Stdout, cmd.Stderr = sshTerminal, sshTerminal, sshTerminal
	// ssh asks on its controlling terminal, not on stdin.
	cmd.SysProcAttr = &syscall.SysProcAttr{Setsid: true, Setctty: true}
	go func() {
		s.failed = cmd.Run() != nil
		_ = sshTerminal.Close()
		close(s.done)
	}()
	go func() {
		defer close(s.drained)
		buf := make([]byte, 4096)
		for {
			n, err := terminal.Read(buf)
			s.mu.Lock()
			if s.attached {
				_, _ = os.Stderr.Write(buf[:n])
			} else {
				s.held.Write(buf[:n])
			}
			s.mu.Unlock()
			if err != nil {
				return
			}
		}
	}()

	return s, nil
}

// attach shows what each ssh said, lets the user answer what it asks,
// and returns the machines that could not be reached.
func (c *connecting) attach() []string {
	var unreachable []string
	for _, session := range c.sessions {
		asking := false
		select {
		case <-session.done:
		default:
			asking = true
			fmt.Fprintln(os.Stderr, styleTitle.Render("▶ ssh "+session.machine))
		}
		session.mu.Lock()
		_, _ = os.Stderr.Write(session.held.Bytes())
		session.attached = true
		session.mu.Unlock()
		if asking {
			c.answer(session)
		}
		// The connection that stays open in the background may hold
		// the terminal of ssh open, so its end is not a sign to wait for.
		select {
		case <-session.drained:
		case <-time.After(100 * time.Millisecond):
		}
		_ = session.terminal.Close()
		if session.failed {
			unreachable = append(unreachable, session.machine)
		}
	}

	return unreachable
}

// answer passes the keys of the user to the session until it is
// connected. The real terminal must not echo them, they may be a PIN.
func (c *connecting) answer(session *sshSession) {
	stdin := int(os.Stdin.Fd())
	state, err := term.MakeRaw(stdin)
	if err != nil {
		// Without a terminal there is nobody to answer.
		<-session.done

		return
	}
	c.mu.Lock()
	c.restore = func() { _ = term.Restore(stdin, state) }
	c.answering = session
	if !c.reading {
		c.reading = true
		go c.readKeys()
	}
	c.mu.Unlock()
	defer c.restoreTerminal()

	// ssh breaks its lines by the size of the real terminal.
	_ = pty.InheritSize(os.Stdin, session.terminal)
	resized := make(chan os.Signal, 1)
	signal.Notify(resized, syscall.SIGWINCH)
	defer signal.Stop(resized)
	for {
		select {
		case <-session.done:
			return
		case <-resized:
			_ = pty.InheritSize(os.Stdin, session.terminal)
		}
	}
}

// readKeys gives what the user types to the session that is answered.
// Nothing reads stdin after the update began, so that this keeps waiting
// for a key does no harm.
func (c *connecting) readKeys() {
	buf := make([]byte, 256)
	for {
		n, err := os.Stdin.Read(buf)
		c.mu.Lock()
		if c.answering != nil {
			_, _ = c.answering.terminal.Write(buf[:n])
		}
		c.mu.Unlock()
		if err != nil {
			return
		}
	}
}

// restoreTerminal undoes what answer did to the real terminal. A signal
// that ends us calls it too.
func (c *connecting) restoreTerminal() {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.answering = nil
	if c.restore != nil {
		c.restore()
		c.restore = nil
	}
}

func disconnect(dir string, machines []string) {
	for _, machine := range machines {
		argv := sshWith([]string{"-O", "exit"}, machine)
		_ = command(argv[0], argv[1:]...).Run()
	}
	_ = os.RemoveAll(dir)
}

// machines are the ssh destinations that an update of the host talks to.
func (h Host) machines() []string {
	if h.Deploy.BuildOn == "" || h.Deploy.BuildOn == h.Deploy.Target {
		return []string{h.Deploy.Target}
	}

	return []string{h.Deploy.BuildOn, h.Deploy.Target}
}

// unreachableError says that a host was left alone because there is no
// ssh connection to one of its machines.
type unreachableError struct{ machine string }

func (e unreachableError) Error() string { return "no ssh connection to " + e.machine }

// reachable returns an unreachableError if a machine of the host is
// among the unreachable ones.
func (h Host) reachable(unreachable []string) error {
	for _, machine := range h.machines() {
		if slices.Contains(unreachable, machine) {
			return unreachableError{machine}
		}
	}

	return nil
}
