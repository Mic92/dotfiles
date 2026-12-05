package main

import (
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
