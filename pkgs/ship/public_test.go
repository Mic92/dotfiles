package main

import (
	"os"
	"path/filepath"
	"testing"
)

func TestPinnedFileIsRelativeToTheRepository(t *testing.T) {
	t.Parallel()

	got, err := repoPath("/nix/store/7nr26151dgcjf9jf7ba4g9vg749ba7il-source/nixosModules/sshd/ca.pub")
	if err != nil || got != "nixosModules/sshd/ca.pub" {
		t.Errorf("repoPath = %q, %v", got, err)
	}
	if _, err := repoPath("/nix/store/7nr26151dgcjf9jf7ba4g9vg749ba7il-ca.pub"); err == nil {
		t.Error("a file that was copied to the store on its own has no place in the repository")
	}
}

func TestPinnedCredentialNamesItsGroup(t *testing.T) {
	t.Parallel()

	group, name, err := pinnedSecret("ssh-ca.public-key@public")
	if err != nil || group != "public" || name != "ssh-ca.public-key" {
		t.Errorf("pinnedSecret = %q, %q, %v", group, name, err)
	}
	if _, _, err := pinnedSecret("token"); err == nil {
		t.Error("a credential without a group cannot be looked up from here")
	}
}

func TestWritePublicWritesOnlyFilesThatDiffer(t *testing.T) {
	t.Parallel()

	dir := t.TempDir()
	same, other := filepath.Join(dir, "same"), filepath.Join(dir, "sub", "other")
	if err := os.WriteFile(same, []byte("value\n\n"), 0o600); err != nil {
		t.Fatal(err)
	}

	if changed, err := writePublic(same, []byte("value"), false); err != nil || changed {
		t.Errorf("whitespace at the end is not a difference: %v, %v", changed, err)
	}
	if changed, err := writePublic(other, []byte("new"), true); err != nil || !changed {
		t.Errorf("check: %v, %v", changed, err)
	}
	if _, err := os.Stat(other); err == nil {
		t.Error("a check must not write")
	}
	if changed, err := writePublic(other, []byte("new"), false); err != nil || !changed {
		t.Errorf("write: %v, %v", changed, err)
	}
	if content, _ := os.ReadFile(other); string(content) != "new\n" {
		t.Errorf("content = %q", content)
	}
}
