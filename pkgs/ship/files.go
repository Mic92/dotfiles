package main

import (
	"bytes"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"sort"
	"strconv"
	"strings"
)

// stage fetches the install files of a host into dir, which is laid out
// like the root of the host.
func stage(r *Repo, host Host, dir string) error {
	var files map[string]InstallFile

	err := step("Reading what "+host.Name+" keeps on disk", func() error {
		var err error
		files, err = r.InstallFiles(host)

		return err
	})
	if err != nil {
		return err
	}
	paths := make([]string, 0, len(files))
	for path := range files {
		paths = append(paths, path)
	}
	sort.Strings(paths)
	refs := make([]secretRef, len(paths))
	for i, path := range paths {
		refs[i] = secretRef{files[path].Group, files[path].Name}
	}

	return step("Fetching "+count(len(paths), "secret")+" of "+host.Name, func() error {
		for i, secret := range r.Secrets(refs) {
			file := files[paths[i]]
			if secret.err != nil {
				return fmt.Errorf("%s/%s could not be read, `ship secrets status %s` shows what is missing\n%w", file.Group, file.Name, host.Name, secret.err)
			}
			if err := place(dir, paths[i], file, secret.value); err != nil {
				return err
			}
		}

		return nil
	})
}

func place(dir, path string, file InstallFile, value []byte) error {
	dest := filepath.Join(dir, path)
	if file.Unpack {
		return unpack(dest, value)
	}
	mode, err := strconv.ParseUint(file.Mode, 8, 32)
	if err != nil {
		return fmt.Errorf("mode %q of %s: %w", file.Mode, path, err)
	}
	if err := os.MkdirAll(filepath.Dir(dest), 0o755); err != nil {
		return err
	}
	// The file may exist with a mode that does not allow writing.
	if err := os.Remove(dest); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return err
	}

	return os.WriteFile(dest, value, fs.FileMode(mode))
}

// unpack extracts a tar archive below dest. tar refuses entries that
// would leave it.
func unpack(dest string, archive []byte) error {
	if err := os.MkdirAll(dest, 0o700); err != nil {
		return err
	}

	cmd := command("tar", "-xf", "-", "-C", dest, "--no-same-owner")
	cmd.Stdin = bytes.NewReader(archive)

	if out, err := cmd.CombinedOutput(); err != nil {
		return fmt.Errorf("%w\n%s", err, strings.TrimSpace(string(out)))
	}

	return nil
}

// archive packs what is below dir for the root of a host, owned by root.
func archive(dir string) ([]byte, error) {
	return command("tar", "-cf", "-", "-C", dir, "--owner=0", "--group=0", ".").Output()
}

// placeScript is a shell script that puts the files of an archive on its
// stdin below root. The archive is not unpacked there directly. That
// would give directories such as /etc the modes of the archive, and the
// tar of macOS refuses to unpack through the link that /var is there.
func placeScript(root string) string {
	return `
set -eu
umask 077
staged=$(mktemp -d)
trap 'rm -rf "$staged"' EXIT
tar -xpf - -C "$staged"
(cd "$staged" && find . -type f) | while read -r file; do
  mkdir -p "$(dirname "` + root + `/$file")"
  mv -f "$staged/$file" "` + root + `/$file"
done
`
}

// bunker-creds seals a key that it finds when it starts, so it is started
// again when the host already runs it.
const restartDaemon = `
if command -v systemctl > /dev/null 2>&1; then
  if systemctl cat bunker-creds-keygen.service > /dev/null 2>&1; then
    systemctl restart bunker-creds-keygen.service
    systemctl try-restart bunker-creds.service
  fi
elif launchctl print system/org.nixos.bunker-creds > /dev/null 2>&1; then
  launchctl kickstart -k system/org.nixos.bunker-creds
fi
`

func push(r *Repo, name, target string) error {
	host, err := r.Host(name)
	if err != nil {
		return err
	}
	if target == "" {
		target = host.Deploy.Target
	}

	return withStaged(r, host, func(dir string) error {
		return r.movingBunker(host.Name, dir, func(moves bool) error {
			script := placeScript("") + restartDaemon
			if moves {
				script = stopBunker + script + startBunker
			}

			return step("Copying to "+target, func() error {
				files, err := archive(dir)
				if err != nil {
					return err
				}
				argv := ssh(target, script)
				cmd := command(argv[0], argv[1:]...)
				cmd.Stdin = bytes.NewReader(files)
				if out, err := cmd.CombinedOutput(); err != nil {
					return fmt.Errorf("%w\n%s", err, strings.TrimSpace(string(out)))
				}

				return nil
			})
		})
	})
}

// A host that already runs a bunker gets the one from this machine in its
// place. Its service runs as a user of its own, which has to own the
// files.
const stopBunker = `
systemctl stop bunker.service 2> /dev/null || true
`

const startBunker = `
if [ -d /var/lib/private/secret-bunker ]; then
  chown -R --reference=/var/lib/private/secret-bunker /var/lib/private/secret-bunker
fi
if systemctl cat bunker.service > /dev/null 2>&1; then
  systemctl start bunker.service
fi
`

// movingBunker adds a bunker that lives on this machine to the files in
// dir when host is its home, and retires the local copy once deliver has
// brought the files there.
func (r *Repo) movingBunker(host, dir string, deliver func(moves bool) error) error {
	local, err := r.localBunker()
	if err != nil {
		return err
	}
	home, err := r.BunkerHost()
	if err != nil {
		return err
	}
	if local == "" || host != home {
		return deliver(false)
	}
	// A bunker that is served would be copied half written.
	unlock, err := lockBunker(local)
	if err != nil {
		return err
	}
	defer unlock()

	err = step("Adding the bunker itself", func() error { return placeBunker(local, dir) })
	if err != nil {
		return err
	}
	if err := deliver(true); err != nil {
		return err
	}
	// The copy on this machine would fall behind from now on.
	moved := local + ".moved"
	if err := os.Rename(local, moved); err != nil {
		return err
	}
	done("The bunker lives on " + host + " now. Delete " + moved + " once it runs there.")

	return nil
}

func install(r *Repo, host, target string, extra []string) error {
	known, err := r.Host(host)
	if err != nil {
		return err
	}
	if known.Darwin {
		return fmt.Errorf("%s runs macOS, which nixos-anywhere cannot install", host)
	}
	if target == "" {
		target = known.Deploy.Target
	}

	local, err := r.localBunker()
	if err != nil {
		return err
	}
	bunkerHost, err := r.BunkerHost()
	if err != nil {
		return err
	}
	if local != "" && host != bunkerHost {
		fmt.Fprintln(out, styleFail.Render("! ")+"The bunker still lives on this machine. "+host+
			" cannot reach it until "+bunkerHost+" is installed.")
	}

	return withStaged(r, known, func(dir string) error {
		return r.movingBunker(host, dir, func(bool) error {
			headline("Installing " + host + " on " + target)
			report := filepath.Join(r.dir, hardwareReport(host))
			// The error is ignored, because a new host has no report yet.
			before, _ := os.ReadFile(report)
			// nixos-anywhere asks questions, such as the passphrase of a disk.
			cmd := command("nixos-anywhere", installArgs(host, dir, target, extra)...)
			cmd.Dir = r.dir
			cmd.Stdin, cmd.Stdout, cmd.Stderr = os.Stdin, os.Stdout, os.Stderr
			if err := cmd.Run(); err != nil {
				return errors.Join(fmt.Errorf("nixos-anywhere: %w", err), restoreReport(report, before))
			}
			if after, err := os.ReadFile(report); err == nil && !bytes.Equal(before, after) {
				done(hardwareReport(host) + " changed, commit it")
			}
			done(host + " is installed")

			return nil
		})
	})
}

// hardwareReport is the file of a host that holds what nixos-facter found
// on its machine. The NixOS configuration reads it.
func hardwareReport(host string) string {
	return filepath.Join("machines", host, "facter.json")
}

// installArgs lets nixos-anywhere write the hardware report. It does so
// after the installer has booted and before it evaluates the host, and it
// tells git about a new file by itself.
func installArgs(host, files, target string, extra []string) []string {
	return slices.Concat([]string{
		"--extra-files", files,
		"--generate-hardware-config", "nixos-facter", hardwareReport(host),
		"--flake", ".#" + host, target,
	}, extra)
}

// restoreReport undoes what a failed install did to the hardware report.
// nixos-anywhere empties the file before it asks the machine, so a failed
// connection leaves an empty report behind.
func restoreReport(report string, before []byte) error {
	info, err := os.Stat(report)
	if err != nil || info.Size() > 0 {
		return nil //nolint:nilerr // Without a file there is nothing to undo.
	}
	if before == nil {
		return os.Remove(report)
	}

	return os.WriteFile(report, before, info.Mode())
}

// withStaged fetches the install files into a directory in memory that is
// removed afterwards. A bunker on this machine is stopped before use runs,
// so that its files can be copied.
func withStaged(r *Repo, host Host, use func(dir string) error) error {
	tmp, err := os.MkdirTemp(os.Getenv("XDG_RUNTIME_DIR"), "ship-")
	if err != nil {
		return err
	}
	defer os.RemoveAll(tmp)
	dir := filepath.Join(tmp, "root")
	if err := os.Mkdir(dir, 0o755); err != nil {
		return err
	}
	err = r.withBunker(func() error {
		if err := requireGenerated(r, host.Name); err != nil {
			return err
		}

		return stage(r, host, dir)
	})
	if err != nil {
		return err
	}

	return use(dir)
}
