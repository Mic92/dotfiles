package main

import (
	"errors"
	"os"
	"path/filepath"
	"slices"
	"testing"
)

func TestPlaceBunkerCopiesTheDatabaseAndItsKeys(t *testing.T) {
	t.Parallel()

	local, root := t.TempDir(), t.TempDir()
	for _, name := range []string{bunkerDB, bunkerDB + "-wal", bunkerKey, operationalKey, "lock", "serve.log"} {
		if err := os.WriteFile(filepath.Join(local, name), []byte(name), 0o600); err != nil {
			t.Fatal(err)
		}
	}

	if err := placeBunker(local, root); err != nil {
		t.Fatal(err)
	}

	entries, err := os.ReadDir(filepath.Join(root, bunkerStateDir))
	if err != nil {
		t.Fatal(err)
	}

	names := make([]string, 0, len(entries))

	for _, entry := range entries {
		info, err := entry.Info()
		if err != nil {
			t.Fatal(err)
		}

		if info.Mode().Perm() != 0o600 {
			t.Errorf("%s has mode %o", entry.Name(), info.Mode().Perm())
		}

		names = append(names, entry.Name())
	}

	// The lock and the log belong to this machine.
	want := []string{bunkerDB, bunkerDB + "-wal", operationalKey, bunkerKey}
	if !slices.Equal(names, want) {
		t.Errorf("copied %v, want %v", names, want)
	}
}

func bunkerRepo(t *testing.T, home string) (*Repo, string) {
	t.Helper()
	t.Setenv("XDG_STATE_HOME", t.TempDir())

	dir := t.TempDir()
	if err := os.MkdirAll(filepath.Join(dir, "bunker"), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, idFile), []byte("0123456789abcdef\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	local, err := localBunkerDir("0123456789abcdef")
	if err != nil {
		t.Fatal(err)
	}
	if err := os.MkdirAll(local, 0o700); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(local, bunkerDB), []byte("db"), 0o600); err != nil {
		t.Fatal(err)
	}

	return &Repo{dir: dir, run: func(string, ...string) ([]byte, error) { return []byte(home), nil }}, local
}

//nolint:paralleltest // XDG_STATE_HOME is set for the process.
func TestBunkerMovesToItsHostOnceTheFilesAreThere(t *testing.T) {
	repo, local := bunkerRepo(t, "eve")
	staged := t.TempDir()

	err := repo.movingBunker("eve", staged, func(moves bool) error {
		if !moves {
			t.Error("the host was not told that it gets the bunker")
		}
		if _, err := os.Stat(filepath.Join(staged, bunkerStateDir, bunkerDB)); err != nil {
			t.Error(err)
		}

		return nil
	})
	if err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(local + ".moved"); err != nil {
		t.Error("the local bunker is still in use: ", err)
	}
}

//nolint:paralleltest // XDG_STATE_HOME is set for the process.
func TestBunkerStaysWhenItsFilesWereNotDelivered(t *testing.T) {
	repo, local := bunkerRepo(t, "eve")

	failed := errors.New("no route to host")
	if err := repo.movingBunker("eve", t.TempDir(), func(bool) error { return failed }); !errors.Is(err, failed) {
		t.Fatal(err)
	}
	if _, err := os.Stat(filepath.Join(local, bunkerDB)); err != nil {
		t.Error(err)
	}
}

//nolint:paralleltest // XDG_STATE_HOME is set for the process.
func TestBunkerStaysWhenAnotherHostGetsItsFiles(t *testing.T) {
	repo, local := bunkerRepo(t, "eve")
	staged := t.TempDir()

	err := repo.movingBunker("web1", staged, func(moves bool) error {
		if moves {
			t.Error("web1 is not the home of the bunker")
		}

		return nil
	})
	if err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(filepath.Join(staged, bunkerStateDir)); err == nil {
		t.Error("the bunker was copied to another host")
	}
	if _, err := os.Stat(filepath.Join(local, bunkerDB)); err != nil {
		t.Error(err)
	}
}
