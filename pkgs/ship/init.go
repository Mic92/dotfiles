package main

import (
	"bufio"
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"strings"

	"filippo.io/age"
	"filippo.io/age/agessh"
	"filippo.io/age/armor"
	"golang.org/x/term"
)

type initOptions struct {
	admin      string
	recipients []string
	json       bool
	verify     bool
	empty      bool
}

// initResult is what `init` prints on stdout. The recovery key is only
// set by the run that made it, and it is not stored anywhere.
type initResult struct {
	BunkerID          string `json:"bunker_id"`
	AdminID           string `json:"admin_id"`
	RecoveryRecipient string `json:"recovery_recipient"`
	RecoveryKey       string `json:"recovery_key,omitempty"`
}

func (result initResult) print(w io.Writer, asJSON bool) error {
	if asJSON {
		encoder := json.NewEncoder(w)
		encoder.SetIndent("", "  ")

		return encoder.Encode(result)
	}
	if result.RecoveryKey == "" {
		return nil
	}
	fmt.Fprintln(out, "\n"+styleTitle.Render("Recovery key")+styleDim.Render(" (shown once, not stored anywhere)")+"\n")
	fmt.Fprintln(w, result.RecoveryKey)
	fmt.Fprintln(out, "\nWithout it the backups of the bunker cannot be read.\n"+
		"Run `ship init --verify-recovery` once you have stored it.")
	fmt.Fprintln(out)

	return nil
}

func initShip(r *Repo, opts initOptions) error {
	if opts.verify {
		return verifyRecovery(r, os.Stdin)
	}

	cli, err := r.cli()
	if err != nil {
		return err
	}

	var result initResult

	err = step("Admin key of "+opts.admin, func() error {
		result.AdminID, err = adminKey(r, cli, opts.admin)

		return err
	})
	if err != nil {
		return err
	}

	err = step("Recovery key", func() error {
		result.RecoveryRecipient, result.RecoveryKey, err = recoveryKey(r, opts.recipients)

		return err
	})
	if err != nil {
		return err
	}
	// The key is shown before its recipient is written. A run that dies
	// in between has made a key that nothing depends on.
	if err := result.print(os.Stdout, false); err != nil {
		return err
	}

	if err := r.write(backupFile, result.RecoveryRecipient); err != nil {
		return err
	}

	if result.BunkerID, err = r.readTrimmed(idFile); err != nil {
		return err
	}

	if result.BunkerID == "" {
		err := step("New bunker on this machine", func() error {
			result.BunkerID, err = createBunker(r, cli, opts.admin, result)

			return err
		})
		if err != nil {
			return err
		}
	}

	if opts.json {
		if err := result.print(os.Stdout, true); err != nil {
			return err
		}
	}

	local, err := r.localBunker()
	if err != nil {
		return err
	}

	if local == "" {
		done("The bunker " + styleDim.Render(result.BunkerID[:12]) + " runs on its host")

		return nil
	}

	if opts.empty {
		done("The bunker is empty. `ship secrets apply` generates what you do not store first.")

		return nil
	}

	return fillBunker(r)
}

// adminKey returns the id of the client key of this machine, which it
// makes if there is none, and writes it into the repository.
func adminKey(r *Repo, cli, admin string) (string, error) {
	out, err := r.run(cli, "key", "generate", "client")
	if err != nil {
		return "", err
	}

	id := strings.TrimSpace(string(out))
	file := filepath.Join(adminDir, admin)

	committed, err := r.readTrimmed(file)
	if err != nil {
		return "", err
	}

	if committed != "" && committed != id {
		return "", fmt.Errorf("%s names another key than the client key of this machine.\n"+
			"Import the key with `secret-bunker-iroh key import client`, or name yourself with --admin", file)
	}

	return id, r.write(file, id)
}

// recoveryKey returns the recipient of the repository. If there is none
// yet it makes a key and returns it as well, encrypted for the recipients
// if there are any.
func recoveryKey(r *Repo, recipients []string) (string, string, error) {
	recipient, err := r.readTrimmed(backupFile)
	if err != nil || recipient != "" {
		return recipient, "", err
	}
	// The bunker reads this kind of key and not yet the hybrid one.
	key, err := age.GenerateX25519Identity() //nolint:staticcheck
	if err != nil {
		return "", "", err
	}

	sealed, err := sealRecovery(key, recipients)

	return key.Recipient().String(), sealed, err
}

// fillBunker generates the secrets and writes their public values into
// the repository.
func fillBunker(r *Repo) error {
	var report applyReport

	err := r.withBunker(func() error {
		err := step("Generating the secrets", func() error {
			var err error
			report, err = r.apply()

			return err
		})
		if err != nil {
			return err
		}

		return writePublicFiles(r, false)
	})
	if err != nil {
		return err
	}

	fmt.Fprintf(out, "\n%s generated, %d to store by hand.\n\n", count(len(report.Generated), "secret"), len(report.Missing))
	fmt.Fprintln(out, styleTitle.Render("Next"))

	for _, next := range []string{
		"commit the files that were written",
		"ship secrets status   what each host still lacks",
		"ship install HOST     the host that runs the bunker takes the bunker with it",
	} {
		fmt.Fprintln(out, "  "+next)
	}

	return nil
}

// createBunker makes the keys and the database of a bunker in the state
// directory of this machine and writes its id into the repository.
func createBunker(r *Repo, cli, admin string, result initResult) (string, error) {
	state, err := stateHome()
	if err != nil {
		return "", err
	}
	if err := os.MkdirAll(state, 0o700); err != nil {
		return "", err
	}
	// The directory is named after the id, which the key gives.
	dir, err := os.MkdirTemp(state, "new-bunker-")
	if err != nil {
		return "", err
	}
	defer os.RemoveAll(dir)
	out, err := r.run(cli, "keygen-endpoint", "--out", filepath.Join(dir, bunkerKey))
	if err != nil {
		return "", err
	}
	id := strings.TrimSpace(string(out))
	if _, err := r.run(cli, "keygen-age", "--out", filepath.Join(dir, operationalKey)); err != nil {
		return "", err
	}
	_, err = r.run(cli, "init", "--db", filepath.Join(dir, bunkerDB),
		"--operational-key", filepath.Join(dir, operationalKey),
		"--backup-pubkey", result.RecoveryRecipient,
		"--admin-id", result.AdminID, "--admin-name", admin)
	if err != nil {
		return "", err
	}
	final, err := localBunkerDir(id)
	if err != nil {
		return "", err
	}
	if err := os.Rename(dir, final); err != nil {
		return "", err
	}

	return id, r.write(idFile, id)
}

// sealRecovery returns the key as it is shown: in clear, or encrypted for
// the recipients, which are age recipients or ssh public keys.
func sealRecovery(key *age.X25519Identity, recipients []string) (string, error) {
	if len(recipients) == 0 {
		return key.String(), nil
	}
	var parsed []age.Recipient

	for _, text := range recipients {
		var (
			some []age.Recipient
			one  age.Recipient
			err  error
		)
		if strings.HasPrefix(text, "age1") {
			some, err = age.ParseRecipients(strings.NewReader(text)) //nolint:staticcheck // As for the key itself.
		} else {
			one, err = agessh.ParseRecipient(text) //nolint:staticcheck // ssh keys are what people have.
			some = []age.Recipient{one}
		}

		if err != nil {
			return "", fmt.Errorf("recipient %q: %w", text, err)
		}

		parsed = append(parsed, some...)
	}
	var sealed bytes.Buffer
	armored := armor.NewWriter(&sealed)
	plain, err := age.Encrypt(armored, parsed...)
	if err != nil {
		return "", err
	}
	fmt.Fprintln(plain, key.String())
	if err := errors.Join(plain.Close(), armored.Close()); err != nil {
		return "", err
	}

	return strings.TrimSpace(sealed.String()), nil
}

// verifyRecovery checks that the key that the user stored is the one that
// the backups are encrypted for.
func verifyRecovery(r *Repo, input io.Reader) error {
	recipient, err := r.readTrimmed(backupFile)
	if err != nil {
		return err
	}
	if recipient == "" {
		return fmt.Errorf("%s does not exist, run `ship init` first", backupFile)
	}
	var line string
	if file, ok := input.(*os.File); ok && term.IsTerminal(int(file.Fd())) {
		fmt.Fprint(out, "Recovery key: ")
		typed, err := term.ReadPassword(int(file.Fd()))
		fmt.Fprintln(out)
		if err != nil {
			return err
		}
		line = string(typed)
	} else if scanner := bufio.NewScanner(input); scanner.Scan() {
		line = scanner.Text()
	}
	key, err := age.ParseX25519Identity(strings.TrimSpace(line))
	if err != nil {
		return errors.New("this is not an age secret key")
	}
	if key.Recipient().String() != recipient {
		return fmt.Errorf("this key does not belong to %s", backupFile)
	}
	done("The key belongs to " + backupFile)

	return nil
}
