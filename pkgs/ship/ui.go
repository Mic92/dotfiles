package main

import (
	"bytes"
	"fmt"
	"io"
	"os"
	"slices"
	"strings"
	"sync"
	"time"

	"github.com/charmbracelet/lipgloss"
	"github.com/charmbracelet/x/ansi"
	"golang.org/x/term"
)

var (
	styleOK    = lipgloss.NewStyle().Foreground(lipgloss.Color("2")).Bold(true)
	styleFail  = lipgloss.NewStyle().Foreground(lipgloss.Color("1")).Bold(true)
	styleBusy  = lipgloss.NewStyle().Foreground(lipgloss.Color("5"))
	styleDim   = lipgloss.NewStyle().Faint(true)
	styleHost  = lipgloss.NewStyle().Foreground(lipgloss.Color("4")).Bold(true)
	styleTag   = lipgloss.NewStyle().Foreground(lipgloss.Color("6"))
	styleTitle = lipgloss.NewStyle().Bold(true)

	frames = []string{"⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"}

	// Progress goes to stderr, so that stdout stays usable in a pipe.
	out         io.Writer = os.Stderr
	interactive           = term.IsTerminal(int(os.Stderr.Fd()))
)

const (
	clearLine = "\r\033[2K"
	tick      = 80 * time.Millisecond
)

func headline(text string) { fmt.Fprintln(out, styleTitle.Render("▶ "+text)) }

// count returns "1 file" or "3 files".
func count(n int, noun string) string {
	if n == 1 {
		return "1 " + noun
	}

	return fmt.Sprintf("%d %ss", n, noun)
}

func done(text string) { fmt.Fprintln(out, styleOK.Render("✓ ")+text) }

func width() int {
	if w, _, err := term.GetSize(int(os.Stderr.Fd())); err == nil && w > 0 {
		return w
	}

	return 80
}

// step runs work and shows whether it succeeded. On a terminal a spinner
// turns while it runs.
func step(title string, work func() error) error {
	stop := func() {}
	if interactive {
		quit, stopped := make(chan struct{}), make(chan struct{})
		go func() {
			defer close(stopped)
			for frame := 0; ; frame++ {
				fmt.Fprint(out, clearLine+styleBusy.Render(frames[frame%len(frames)])+" "+title)
				select {
				case <-quit:
					fmt.Fprint(out, clearLine)

					return
				case <-time.After(tick):
				}
			}
		}()
		stop = func() { close(quit); <-stopped }
	}
	err := work()
	stop()
	if err != nil {
		fmt.Fprintln(out, styleFail.Render("✗ ")+title)

		return err
	}
	done(title)

	return nil
}

func printHosts(hosts []Host) {
	nameWidth := 0
	for _, host := range hosts {
		nameWidth = max(nameWidth, len(host.Name))
	}
	for _, host := range hosts {
		via := ""
		if host.Deploy.BuildOn != "" {
			via = styleDim.Render("  built on " + host.Deploy.BuildOn)
		}
		if host.Deploy.Explicit {
			via += styleDim.Render("  explicit")
		}
		if host.Darwin {
			via += styleDim.Render("  macOS")
		}
		fmt.Printf("%s  %-22s %s%s\n",
			styleHost.Render(fmt.Sprintf("%-*s", nameWidth, host.Name)),
			host.Deploy.Target, styleTag.Render(strings.Join(host.Tags, " ")), via)
	}
}

type taskState int

const (
	waiting taskState = iota
	running
	succeeded
	failed
)

// task is one line of a board.
type task struct {
	name     string
	state    taskState
	last     string
	started  time.Time
	finished time.Time
}

// board shows tasks that run at the same time, one line each, with the
// last line of output of each task.
type board struct {
	mu      sync.Mutex
	tasks   []*task
	drawn   bool
	verbose bool
	quit    chan struct{}
	stopped chan struct{}
}

func newBoard(names []string, verbose bool) *board {
	b := &board{verbose: verbose, quit: make(chan struct{}), stopped: make(chan struct{})}
	for _, name := range names {
		b.tasks = append(b.tasks, &task{name: name})
	}
	// The output of the builds scrolls in verbose mode, which a board
	// that redraws itself would garble.
	if !interactive || verbose {
		close(b.stopped)

		return b
	}
	go func() {
		defer close(b.stopped)
		for frame := 0; ; frame++ {
			b.draw(frame)
			select {
			case <-b.quit:
				b.draw(frame)

				return
			case <-time.After(tick):
			}
		}
	}()

	return b
}

func (b *board) close() {
	close(b.quit)
	<-b.stopped
}

func (b *board) draw(frame int) {
	b.mu.Lock()
	defer b.mu.Unlock()
	var screen bytes.Buffer
	if b.drawn {
		fmt.Fprintf(&screen, "\033[%dA", len(b.tasks))
	}
	b.drawn = true
	columns := width()
	nameWidth := 0
	for _, t := range b.tasks {
		nameWidth = max(nameWidth, len(t.name))
	}
	for _, t := range b.tasks {
		line := t.render(frame, nameWidth)
		screen.WriteString(clearLine + ansi.Truncate(line, columns-1, "…") + "\n")
	}
	_, _ = out.Write(screen.Bytes())
}

func (t *task) render(frame, nameWidth int) string {
	name := styleHost.Render(fmt.Sprintf("%-*s", nameWidth, t.name))
	switch t.state {
	case waiting:
		return styleDim.Render("·") + " " + name + "  " + styleDim.Render("waiting")
	case running:
		elapsed := time.Since(t.started).Round(time.Second)

		return styleBusy.Render(frames[frame%len(frames)]) + " " + name + "  " +
			styleDim.Render(fmt.Sprintf("%-6s %s", elapsed, t.last))
	case succeeded:
		return styleOK.Render("✓") + " " + name + "  " + styleDim.Render(t.duration())
	case failed:
		return styleFail.Render("✗") + " " + name + "  " + styleFail.Render("failed") + " " + styleDim.Render(t.duration())
	}

	return name
}

func (t *task) duration() string { return t.finished.Sub(t.started).Round(time.Second).String() }

func (b *board) start(t *task) {
	b.mu.Lock()
	defer b.mu.Unlock()
	t.state, t.started = running, time.Now()
}

func (b *board) finish(t *task, err error) {
	b.mu.Lock()
	t.state, t.finished = succeeded, time.Now()
	if err != nil {
		t.state = failed
	}
	b.mu.Unlock()
	if !interactive || b.verbose {
		fmt.Fprintln(out, t.render(0, len(t.name)))
	}
}

// output returns a writer for the output of a task. The board shows the
// last line of it.
func (b *board) output(t *task) io.Writer { return &taskOutput{board: b, task: t} }

type taskOutput struct {
	board   *board
	task    *task
	partial []byte
}

func (o *taskOutput) Write(data []byte) (int, error) {
	o.partial = append(o.partial, data...)
	for {
		end := bytes.IndexAny(o.partial, "\r\n")
		if end < 0 {
			return len(data), nil
		}
		line := strings.TrimSpace(ansi.Strip(string(o.partial[:end])))
		o.partial = o.partial[end+1:]
		if line == "" {
			continue
		}
		if o.board.verbose {
			fmt.Fprintln(out, styleHost.Render(o.task.name)+styleDim.Render(" │ ")+line)

			continue
		}
		o.board.mu.Lock()
		o.task.last = line
		o.board.mu.Unlock()
	}
}

// lastLines returns the end of the output of a command. The line in
// which nixos-rebuild repeats its whole ssh command is left out, the
// lines before it say what failed.
func lastLines(text string, lines int) string {
	all := slices.DeleteFunc(strings.Split(strings.TrimRight(text, "\n"), "\n"), func(line string) bool {
		return strings.HasPrefix(line, "Command '") && strings.Contains(line, "returned non-zero exit status")
	})

	return strings.Join(all[max(0, len(all)-lines):], "\n")
}
