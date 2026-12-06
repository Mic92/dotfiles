package main

import (
	"archive/tar"
	"bytes"
	"errors"
	"io"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func tarOf(t *testing.T, files map[string]string) []byte {
	t.Helper()
	var buf bytes.Buffer
	w := tar.NewWriter(&buf)
	for name, content := range files {
		if err := w.WriteHeader(&tar.Header{Name: name, Mode: 0o600, Size: int64(len(content)), Typeflag: tar.TypeReg}); err != nil {
			t.Fatal(err)
		}
		if _, err := w.Write([]byte(content)); err != nil {
			t.Fatal(err)
		}
	}
	w.Close()

	return buf.Bytes()
}

func fakeRepo(t *testing.T, secrets map[string][]byte) *Repo {
	t.Helper()

	return &Repo{run: func(name string, args ...string) ([]byte, error) {
		line := strings.Join(args, " ")
		switch {
		case strings.Contains(line, "installFiles"):
			return []byte(`{
				"/etc/ssh/ssh_host_ed25519_key": {"group": "shared", "name": "ssh-host-key-web1", "mode": "0400", "unpack": false},
				"/etc/ssh/ssh_host_ed25519_key.pub": {"group": "shared", "name": "ssh-host-key-web1.public-key", "mode": "0444", "unpack": false},
				"/var/lib/sbctl": {"group": "host-web1", "name": "sbctl-keys.service/keys", "mode": "0400", "unpack": true}
			}`), nil
		case strings.Contains(line, ".#bunker"):
			key := args[len(args)-3] + "/" + args[len(args)-1]
			if value, ok := secrets[key]; ok {
				return value, nil
			}

			return nil, errors.New("denied")
		}
		t.Fatalf("unexpected command: %s %s", name, line)

		return nil, nil
	}}
}

func TestStageWritesFilesWithTheirModes(t *testing.T) {
	t.Parallel()

	repo := fakeRepo(t, map[string][]byte{
		"shared/ssh-host-key-web1":            []byte("private"),
		"shared/ssh-host-key-web1.public-key": []byte("public"),
		"host-web1/sbctl-keys.service/keys":   tarOf(t, map[string]string{"keys/PK/PK.key": "pk"}),
	})
	dir := t.TempDir()
	if err := stage(repo, Host{Name: "web1"}, dir); err != nil {
		t.Fatal(err)
	}
	for path, want := range map[string]struct {
		content string
		mode    os.FileMode
	}{
		"etc/ssh/ssh_host_ed25519_key":     {"private", 0o400},
		"etc/ssh/ssh_host_ed25519_key.pub": {"public", 0o444},
		"var/lib/sbctl/keys/PK/PK.key":     {"pk", 0o600},
	} {
		content, err := os.ReadFile(filepath.Join(dir, path))
		if err != nil {
			t.Fatal(err)
		}
		info, _ := os.Stat(filepath.Join(dir, path))
		if string(content) != want.content || info.Mode().Perm() != want.mode {
			t.Errorf("%s: got %q with mode %o", path, content, info.Mode().Perm())
		}
	}
	// A second run replaces the read-only files.
	if err := stage(repo, Host{Name: "web1"}, dir); err != nil {
		t.Fatal(err)
	}
}

func TestStageFailsWhenASecretIsMissing(t *testing.T) {
	t.Parallel()

	repo := fakeRepo(t, map[string][]byte{"shared/ssh-host-key-web1": []byte("private")})
	if err := stage(repo, Host{Name: "web1"}, t.TempDir()); err == nil {
		t.Fatal("expected an error")
	}
}

func TestUnpackRefusesToLeaveTheDirectory(t *testing.T) {
	t.Parallel()

	if err := unpack(t.TempDir(), tarOf(t, map[string]string{"../escape": "x"})); err == nil {
		t.Fatal("expected an error")
	}
}

func TestArchiveKeepsTheModeAndBelongsToRoot(t *testing.T) {
	t.Parallel()

	dir := t.TempDir()
	if err := place(dir, "/etc/ssh/key", InstallFile{Mode: "0400"}, []byte("k")); err != nil {
		t.Fatal(err)
	}

	packed, err := archive(dir)
	if err != nil {
		t.Fatal(err)
	}

	reader := tar.NewReader(bytes.NewReader(packed))

	for {
		header, err := reader.Next()
		if errors.Is(err, io.EOF) {
			t.Fatal("the key is not in the archive")
		}

		if err != nil {
			t.Fatal(err)
		}

		if header.Name == "./etc/ssh/key" {
			if header.Mode != 0o400 || header.Uid != 0 {
				t.Errorf("mode %o uid %d", header.Mode, header.Uid)
			}

			return
		}
	}
}

func TestSelect(t *testing.T) {
	t.Parallel()

	hosts := []Host{
		{Name: "a", Tags: []string{"backup"}},
		{Name: "b", Deploy: Deploy{Explicit: true}, Tags: []string{"backup"}},
		{Name: "c"},
	}
	names := func(names []string, tag string) string {
		selected, err := Select(hosts, names, tag)
		if err != nil {
			return "error"
		}
		var out []string
		for _, host := range selected {
			out = append(out, host.Name)
		}

		return strings.Join(out, ",")
	}
	for _, c := range []struct {
		names []string
		tag   string
		want  string
	}{
		{nil, "", "a,c"},
		{[]string{"b"}, "", "b"},
		{nil, "backup", "a,b"},
		{[]string{"x"}, "", "error"},
		{[]string{"a"}, "backup", "error"},
		{nil, "none", "error"},
	} {
		if got := names(c.names, c.tag); got != c.want {
			t.Errorf("Select(%v, %q) = %s, want %s", c.names, c.tag, got, c.want)
		}
	}
}

func TestRebuildArgs(t *testing.T) {
	t.Parallel()

	host := Host{Name: "eva", Deploy: Deploy{Target: "root@eva.i", BuildOn: "root@eve.i"}}
	got := strings.Join(rebuildArgs(host, "boot"), " ")
	if got != "boot --flake .#eva --target-host root@eva.i --build-host root@eve.i" {
		t.Error(got)
	}
}

func TestTaskOutputKeepsTheLastLine(t *testing.T) {
	t.Parallel()

	b := &board{}
	task := &task{}
	w := b.output(task)
	for _, part := range []string{"building\ncopying 3 pa", "ths\r\n\x1b[1mactivating\x1b[0m\npartial"} {
		if _, err := w.Write([]byte(part)); err != nil {
			t.Fatal(err)
		}
	}
	if task.last != "activating" {
		t.Errorf("got %q", task.last)
	}
}

func TestFailedUpdateShowsWhatBrokeAndWhatToDo(t *testing.T) {
	t.Parallel()

	log := "building\nPre-switch check 'bunker-pinned' failed\nCommand 'ssh -o A root@host -- sh' returned non-zero exit status 1.\n"
	if got := lastLines(log, 2); got != "building\nPre-switch check 'bunker-pinned' failed" {
		t.Errorf("lastLines = %q", got)
	}

	if !strings.Contains(advice(log), "ship secrets apply --write-public") || advice("other") != "" {
		t.Errorf("advice = %q", advice(log))
	}
}

func TestHostsReadsDarwinHosts(t *testing.T) {
	t.Parallel()

	repo := &Repo{run: func(string, ...string) ([]byte, error) {
		return []byte(`{
			"hosts": {"eve": {"tags": ["backup"], "deploy": {"target": "root@eve.i"}}},
			"darwinHosts": {"evo": {"deploy": {"target": "root@evo.r", "explicit": true}}}
		}`), nil
	}}
	hosts, err := repo.Hosts()
	if err != nil {
		t.Fatal(err)
	}
	if len(hosts) != 2 || hosts[0].Name != "eve" || hosts[0].Darwin {
		t.Errorf("%+v", hosts)
	}
	if evo := hosts[1]; evo.Name != "evo" || !evo.Darwin || evo.Deploy.Target != "root@evo.r" {
		t.Errorf("%+v", evo)
	}
}

func TestDarwinSwitchCopiesAndActivates(t *testing.T) {
	t.Setenv("NIX_SSHOPTS", "-p 2222")

	const system = "/nix/store/abc-darwin-system"
	steps := darwinSwitch("root@evo.r", system)
	got := make([]string, 0, len(steps))
	for _, step := range steps {
		got = append(got, strings.Join(step, " "))
	}
	want := []string{
		"nix copy --no-check-sigs --to ssh-ng://root@evo.r?remote-program=/run/current-system/sw/bin/nix-daemon " + system,
		"ssh -p 2222 root@evo.r " + system + "/sw/bin/nix-env -p /nix/var/nix/profiles/system --set " + system +
			" && " + system + "/activate",
	}
	if strings.Join(got, "\n") != strings.Join(want, "\n") {
		t.Errorf("got\n%s\nwant\n%s", strings.Join(got, "\n"), strings.Join(want, "\n"))
	}
}

func TestUpdateRefusesOtherActionsOnDarwin(t *testing.T) {
	t.Parallel()

	err := checkActions([]Host{{Name: "eve"}, {Name: "evo", Darwin: true}}, "boot")
	if err == nil || !strings.Contains(err.Error(), "evo") {
		t.Errorf("%v", err)
	}
	if err := checkActions([]Host{{Name: "evo", Darwin: true}}, "switch"); err != nil {
		t.Error(err)
	}
}

func TestPlaceScriptKeepsTheModesOfExistingDirectories(t *testing.T) {
	t.Parallel()

	staged, root := t.TempDir(), t.TempDir()
	if err := os.MkdirAll(filepath.Join(staged, "etc/ssh"), 0o700); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(staged, "etc/ssh/key"), []byte("k"), 0o400); err != nil {
		t.Fatal(err)
	}
	if err := os.Mkdir(filepath.Join(root, "etc"), 0o755); err != nil {
		t.Fatal(err)
	}
	// macOS has /var as a link, which its tar does not unpack through.
	if err := os.Symlink("etc", filepath.Join(root, "link")); err != nil {
		t.Fatal(err)
	}
	if err := os.MkdirAll(filepath.Join(staged, "link/sub"), 0o700); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(staged, "link/sub/file"), []byte("f"), 0o400); err != nil {
		t.Fatal(err)
	}
	files, err := archive(staged)
	if err != nil {
		t.Fatal(err)
	}

	cmd := command("sh", "-c", placeScript(root))
	cmd.Stdin = bytes.NewReader(files)
	if out, err := cmd.CombinedOutput(); err != nil {
		t.Fatalf("%v\n%s", err, out)
	}

	for path, want := range map[string]os.FileMode{
		"etc": 0o755, "etc/ssh/key": 0o400, "etc/sub/file": 0o400,
	} {
		info, err := os.Stat(filepath.Join(root, path))
		if err != nil {
			t.Fatal(err)
		}
		if info.Mode().Perm() != want {
			t.Errorf("%s has mode %o, want %o", path, info.Mode().Perm(), want)
		}
	}
}

func TestInstallFilesOfAMacComeFromItsDarwinConfiguration(t *testing.T) {
	t.Parallel()

	var asked string
	repo := &Repo{run: func(_ string, args ...string) ([]byte, error) {
		asked = args[len(args)-1]

		return []byte("{}"), nil
	}}
	if _, err := repo.InstallFiles(Host{Name: "evo", Darwin: true}); err != nil {
		t.Fatal(err)
	}
	if asked != ".#darwinConfigurations.evo.config.ship.installFiles" {
		t.Error(asked)
	}
}

func TestInstallAsksNixosAnywhereForAHardwareReport(t *testing.T) {
	t.Parallel()

	got := strings.Join(installArgs("web1", "/run/files", "root@192.0.2.1", []string{"--debug"}), " ")
	want := "--extra-files /run/files --generate-hardware-config nixos-facter machines/web1/facter.json" +
		" --flake .#web1 root@192.0.2.1 --debug"
	if got != want {
		t.Error(got)
	}
}

func TestFailedInstallKeepsTheOldHardwareReport(t *testing.T) {
	t.Parallel()

	report := filepath.Join(t.TempDir(), "facter.json")
	for _, c := range []struct{ left, old, want string }{
		{left: "", old: "old", want: "old"},
		{left: "new", old: "old", want: "new"},
	} {
		if err := os.WriteFile(report, []byte(c.left), 0o600); err != nil {
			t.Fatal(err)
		}
		if err := restoreReport(report, []byte(c.old)); err != nil {
			t.Fatal(err)
		}
		got, err := os.ReadFile(report)
		if err != nil || string(got) != c.want {
			t.Error(string(got), err)
		}
	}

	if err := os.WriteFile(report, nil, 0o600); err != nil {
		t.Fatal(err)
	}
	if err := restoreReport(report, nil); err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(report); !errors.Is(err, fs.ErrNotExist) {
		t.Error("an empty report of a host that had none is left behind")
	}
}
