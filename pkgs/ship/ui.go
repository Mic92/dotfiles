package main

import (
	"bytes"
	"errors"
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
	styleWarn  = lipgloss.NewStyle().Foreground(lipgloss.Color("3"))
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

const tick = 80 * time.Millisecond

// live is a block of lines at the end of the output that is redrawn in
// place.
type live struct {
	// widths holds how wide each line on the screen is. A terminal that
	// gets narrower wraps them, so the block is taller than its lines.
	widths []int
}

// frame returns what replaces the block on the screen with the lines.
func (l *live) frame(lines []string, columns int) string {
	var screen strings.Builder
	rows := 0
	for _, w := range l.widths {
		rows += max(1, (w+columns-1)/columns)
	}
	if rows > 0 {
		fmt.Fprintf(&screen, "\033[%dA", rows)
	}
	screen.WriteString("\r")
	l.widths = l.widths[:0]
	for _, line := range lines {
		line = ansi.Truncate(line, columns-1, "…")
		l.widths = append(l.widths, ansi.StringWidth(line))
		screen.WriteString(line + "\033[K\n")
	}
	// Rows that are left of lines that were wrapped.
	screen.WriteString("\033[J")

	return screen.String()
}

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
			var spinner live
			for frame := 0; ; frame++ {
				line := styleBusy.Render(frames[frame%len(frames)]) + " " + title
				fmt.Fprint(out, spinner.frame([]string{line}, width()))
				select {
				case <-quit:
					fmt.Fprint(out, spinner.frame(nil, width()))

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
	skipped
)

// task is one line of a board.
type task struct {
	name  string
	state taskState
	// phase is what the task is doing, last the last line it printed.
	phase string
	last  string
	// note is what there is to say about a task that ended.
	note     string
	started  time.Time
	finished time.Time
}

// board shows tasks that run at the same time, one line each, with the
// last line of output of each task.
type board struct {
	mu      sync.Mutex
	tasks   []*task
	live    live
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
	nameWidth := 0
	for _, t := range b.tasks {
		nameWidth = max(nameWidth, len(t.name))
	}
	lines := make([]string, 0, len(b.tasks))
	for _, t := range b.tasks {
		lines = append(lines, t.render(frame, nameWidth))
	}
	_, _ = io.WriteString(out, b.live.frame(lines, width()))
}

func (t *task) render(frame, nameWidth int) string {
	name := styleHost.Render(fmt.Sprintf("%-*s", nameWidth, t.name))
	switch t.state {
	case waiting:
		return styleDim.Render("·") + " " + name + "  " + styleDim.Render("waiting to evaluate")
	case running:
		elapsed := time.Since(t.started).Round(time.Second)

		return styleBusy.Render(frames[frame%len(frames)]) + " " + name + "  " +
			styleDim.Render(fmt.Sprintf("%-6s ", elapsed)) + t.phase + "  " + styleDim.Render(t.last)
	case succeeded:
		return styleOK.Render("✓") + " " + name + "  " + styleDim.Render(t.duration()) + "  " + styleWarn.Render(t.note)
	case failed:
		return styleFail.Render("✗") + " " + name + "  " + styleFail.Render("failed") + " " + styleDim.Render(t.duration())
	case skipped:
		return styleWarn.Render("–") + " " + name + "  " + styleWarn.Render("skipped") + " " + styleDim.Render(t.note)
	}

	return name
}

func (t *task) duration() string { return t.finished.Sub(t.started).Round(time.Second).String() }

func (b *board) start(t *task) {
	b.mu.Lock()
	defer b.mu.Unlock()
	t.state, t.started = running, time.Now()
}

// phase says what a task does from now on.
func (b *board) phase(t *task, phase string) {
	b.mu.Lock()
	t.phase, t.last = phase, ""
	b.mu.Unlock()
	if b.verbose {
		fmt.Fprintln(out, styleHost.Render(t.name)+styleDim.Render(" │ ")+styleTitle.Render(phase))
	}
}

// finish ends a task. The note is shown next to one that succeeded.
func (b *board) finish(t *task, note string, err error) {
	b.mu.Lock()
	t.state, t.note, t.finished = succeeded, note, time.Now()
	if unreachable, is := errors.AsType[unreachableError](err); is {
		t.state, t.note = skipped, unreachable.Error()
	} else if err != nil {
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
		if line == "" || isNoise(line) {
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

// isNoise says whether a line is printed by every run and tells nothing.
func isNoise(line string) bool {
	return strings.HasPrefix(line, "Using saved setting for ") ||
		strings.HasPrefix(line, "warning: setting 'plugin-files' is ignored")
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

// excerpt returns the end of the output of a failed command. Nix prints
// its error before a long trace of where it came from, so the last error
// goes first if the end does not have it.
func excerpt(text string, lines int) string {
	all := strings.Split(strings.TrimRight(text, "\n"), "\n")
	isError := func(line string) bool { return strings.HasPrefix(strings.TrimSpace(line), "error:") }
	end := lastLines(text, lines)
	last := len(all) - 1
	for last >= 0 && !isError(all[last]) {
		last--
	}
	if last < 0 || last >= len(all)-lines {
		return end
	}
	// What the error says continues on the indented lines after it.
	until := last + 1
	for until < len(all) && until < last+5 && strings.HasPrefix(all[until], " ") {
		until++
	}

	return strings.Join(all[last:until], "\n") + "\n…\n" + end
}
