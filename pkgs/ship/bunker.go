package main

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"syscall"
	"time"
)

const (
	// These files of the repository are read by bunker/default.nix and
	// by the module of the host that runs the bunker.
	idFile     = "bunker/id"
	backupFile = "bunker/backup.pub"
	adminDir   = "bunker/ids"

	// Where services.bunker keeps the bunker on its host.
	bunkerStateDir = "/var/lib/secret-bunker"
)

// The files of a bunker, named like services.bunker names them.
const (
	bunkerDB       = "bunker.sqlite"
	bunkerKey      = "server.key"
	operationalKey = "operational.key"
)

func (r *Repo) readTrimmed(path string) (string, error) {
	content, err := os.ReadFile(filepath.Join(r.dir, path))
	if errors.Is(err, fs.ErrNotExist) {
		return "", nil
	}

	return strings.TrimSpace(string(content)), err
}

func (r *Repo) write(path, content string) error {
	full := filepath.Join(r.dir, path)
	if err := os.MkdirAll(filepath.Dir(full), 0o755); err != nil {
		return err
	}
	//nolint:gosec // A public file that is committed.
	if err := os.WriteFile(full, []byte(content+"\n"), 0o644); err != nil {
		return err
	}
	// A flake only sees files that git knows.
	_, err := r.run("git", "add", "--intent-to-add", path)

	return err
}

// cli returns the secret-bunker-iroh program. The package of ship brings
// it along, because asking the flake for it takes seconds.
func (r *Repo) cli() (string, error) {
	if path, err := exec.LookPath("secret-bunker-iroh"); err == nil {
		return path, nil
	}

	out, err := r.run("nix", "build", "--no-link", "--print-out-paths", ".#bunker-cli")
	if err != nil {
		return "", err
	}

	return filepath.Join(strings.TrimSpace(string(out)), "bin", "secret-bunker-iroh"), nil
}

func stateHome() (string, error) {
	if dir := os.Getenv("XDG_STATE_HOME"); dir != "" {
		return filepath.Join(dir, "ship"), nil
	}

	home, err := os.UserHomeDir()

	return filepath.Join(home, ".local", "state", "ship"), err
}

// localBunkerDir is where the bunker with this id lives until its host
// is installed.
func localBunkerDir(id string) (string, error) {
	state, err := stateHome()

	return filepath.Join(state, "bunker-"+id[:min(12, len(id))]), err
}

// localBunker returns the directory of the bunker when it still lives on
// this machine, and "" when it runs on its host.
func (r *Repo) localBunker() (string, error) {
	id, err := r.readTrimmed(idFile)
	if err != nil || id == "" {
		return "", err
	}
	dir, err := localBunkerDir(id)
	if err != nil {
		return "", err
	}
	if _, err := os.Stat(filepath.Join(dir, bunkerDB)); errors.Is(err, fs.ErrNotExist) {
		return "", nil
	} else if err != nil {
		return "", err
	}

	return dir, nil
}

// withBunker runs use while the bunker can be reached. A bunker that
// still lives on this machine is served for that time. Clients find it by
// its id in the local network.
var errBunkerInUse = errors.New("another ship command uses the bunker of this machine")

// lockBunker makes this process the only one that serves or moves the
// bunker in dir.
func lockBunker(dir string) (func(), error) {
	lock, err := os.OpenFile(filepath.Join(dir, "lock"), os.O_CREATE|os.O_RDWR, 0o600)
	if err != nil {
		return nil, err
	}

	if err := syscall.Flock(int(lock.Fd()), syscall.LOCK_EX|syscall.LOCK_NB); err != nil {
		_ = lock.Close()

		return nil, errBunkerInUse
	}

	return func() { _ = lock.Close() }, nil
}

func (r *Repo) withBunker(use func() error) error {
	dir, err := r.localBunker()
	if err != nil {
		return err
	}
	if dir == "" {
		return use()
	}
	unlock, err := lockBunker(dir)
	if errors.Is(err, errBunkerInUse) {
		// Another ship command serves it already.
		return use()
	} else if err != nil {
		return err
	}
	defer unlock()
	stop, err := r.serve(dir)
	if err != nil {
		return err
	}
	defer stop()

	return use()
}

func (r *Repo) serve(dir string) (func(), error) {
	// Cancelling interrupts the server, which then closes the database.
	ctx, cancel := context.WithCancel(context.Background())
	exited := make(chan struct{})
	started := false
	err := step("Serving the bunker from "+styleDim.Render(dir), func() error {
		cli, err := r.cli()
		if err != nil {
			return err
		}
		cmd := exec.CommandContext(ctx, cli, "serve",
			"--db", filepath.Join(dir, bunkerDB),
			"--endpoint-key", filepath.Join(dir, bunkerKey),
			"--operational-key", filepath.Join(dir, operationalKey))
		log, err := os.Create(filepath.Join(dir, "serve.log"))
		if err != nil {
			return err
		}
		defer func() { _ = log.Close() }()
		cmd.Stdout, cmd.Stderr = log, log
		cmd.Cancel = func() error { return cmd.Process.Signal(os.Interrupt) }
		cmd.WaitDelay = 10 * time.Second
		// Ctrl-C goes to the whole foreground group. The server has to
		// outlive it until the command has cleaned up.
		cmd.SysProcAttr = &syscall.SysProcAttr{Setpgid: true}
		if err := cmd.Start(); err != nil {
			return err
		}
		started = true

		go func() {
			// The log says why the server stopped.
			_ = cmd.Wait()
			close(exited)
		}()

		return waitForLine(log.Name(), "bunker endpoint id", 30*time.Second, exited)
	})
	stop := func() {
		cancel()

		if started {
			<-exited
		}
	}
	if err != nil {
		stop()

		return nil, err
	}

	return stop, nil
}

func waitForLine(path, text string, limit time.Duration, exited <-chan struct{}) error {
	timeout := time.After(limit)
	for {
		content, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		if strings.Contains(string(content), text) {
			return nil
		}
		select {
		case <-exited:
			return fmt.Errorf("the bunker stopped\n%s", lastLines(string(content), 5))
		case <-timeout:
			return fmt.Errorf("the bunker did not start within %s, see %s", limit, path)
		case <-time.After(100 * time.Millisecond):
		}
	}
}

// placeBunker copies a bunker that lives on this machine into the files
// for its host.
func placeBunker(local, root string) error {
	dest := filepath.Join(root, bunkerStateDir)
	if err := os.MkdirAll(dest, 0o700); err != nil {
		return err
	}
	entries, err := os.ReadDir(local)
	if err != nil {
		return err
	}
	for _, entry := range entries {
		// A database that was not closed cleanly keeps changes in files
		// next to it.
		if !strings.HasPrefix(entry.Name(), bunkerDB) && entry.Name() != bunkerKey && entry.Name() != operationalKey {
			continue
		}
		content, err := os.ReadFile(filepath.Join(local, entry.Name()))
		if err != nil {
			return err
		}
		if err := os.WriteFile(filepath.Join(dest, entry.Name()), content, 0o600); err != nil {
			return err
		}
	}

	return nil
}
