package main

import (
	"bytes"
	"encoding/json"
	"io"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"filippo.io/age"
	"filippo.io/age/armor"
)

func TestVerifyRecoveryComparesWithTheCommittedRecipient(t *testing.T) {
	t.Parallel()

	key, other := mustKey(t), mustKey(t)
	repo := &Repo{dir: t.TempDir()}
	if err := os.MkdirAll(filepath.Join(repo.dir, "bunker"), 0o755); err != nil {
		t.Fatal(err)
	}

	err := os.WriteFile(filepath.Join(repo.dir, backupFile), []byte(key.Recipient().String()+"\n"), 0o600)
	if err != nil {
		t.Fatal(err)
	}

	if err := verifyRecovery(repo, strings.NewReader("  "+key.String()+"\n")); err != nil {
		t.Errorf("the right key was refused: %v", err)
	}
	if err := verifyRecovery(repo, strings.NewReader(other.String())); err == nil {
		t.Error("another key was accepted")
	}
	if err := verifyRecovery(repo, strings.NewReader("not a key")); err == nil {
		t.Error("garbage was accepted")
	}
}

func TestRecoveryKeyForARecipientIsNotShownInClear(t *testing.T) {
	t.Parallel()

	key, reader := mustKey(t), mustKey(t)
	shown, err := sealRecovery(key, []string{reader.Recipient().String()})
	if err != nil {
		t.Fatal(err)
	}
	if strings.Contains(shown, key.String()) {
		t.Fatal("the key is readable")
	}
	plain, err := age.Decrypt(armor.NewReader(strings.NewReader(shown)), reader)
	if err != nil {
		t.Fatal(err)
	}
	got, err := io.ReadAll(plain)
	if err != nil {
		t.Fatal(err)
	}

	if strings.TrimSpace(string(got)) != key.String() {
		t.Errorf("decrypted %q", got)
	}
}

func TestInitResultAsJSON(t *testing.T) {
	t.Parallel()

	var buf bytes.Buffer
	result := initResult{BunkerID: "abc", AdminID: "def", RecoveryRecipient: "age1x", RecoveryKey: "AGE-SECRET-KEY-1X"}
	if err := result.print(&buf, true); err != nil {
		t.Fatal(err)
	}
	var back initResult
	if err := json.Unmarshal(buf.Bytes(), &back); err != nil || back != result {
		t.Errorf("round trip: %+v, %v", back, err)
	}
}

func mustKey(t *testing.T) *age.X25519Identity {
	t.Helper()
	key, err := age.GenerateX25519Identity() //nolint:staticcheck // As in init.go.
	if err != nil {
		t.Fatal(err)
	}

	return key
}
