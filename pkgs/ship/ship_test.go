package main

import (
	"archive/tar"
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"sync"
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
		case strings.Contains(line, "defaults.deploy.evaluator"):
			return []byte(evaluatorNix), nil
		case strings.Contains(line, ".#bunker-apps"):
			return []byte("/apps\n"), nil
		case strings.Contains(line, "installFiles"):
			return []byte(`{
				"/etc/ssh/ssh_host_ed25519_key": {"group": "shared", "name": "ssh-host-key-web1", "mode": "0400", "unpack": false},
				"/etc/ssh/ssh_host_ed25519_key.pub": {"group": "shared", "name": "ssh-host-key-web1.public-key", "mode": "0444", "unpack": false},
				"/var/lib/sbctl": {"group": "host-web1", "name": "sbctl-keys.service/keys", "mode": "0400", "unpack": true}
			}`), nil
		case name == "/apps/bin/bunker":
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

func TestBunkerAppsAreBuiltOnceWithTheEvaluatorOfTheFleet(t *testing.T) {
	t.Parallel()

	var commands []string
	repo := &Repo{run: func(name string, args ...string) ([]byte, error) {
		line := name + " " + strings.Join(args, " ")
		switch {
		case strings.Contains(line, "defaults.deploy.evaluator"):
			return []byte(evaluatorIets), nil
		case name == "/apps/bin/bunker":
			return []byte("secret"), nil
		}
		commands = append(commands, line)

		return []byte("/apps\n"), nil
	}}
	for range 2 {
		if got := repo.Secrets([]secretRef{{"shared", "token"}}); got[0].err != nil {
			t.Fatal(got[0].err)
		}
	}
	if got := strings.Join(commands, "\n"); got != "iets build --builder daemon .#bunker-apps" {
		t.Errorf("got:\n%s", got)
	}
}

func TestTheFlakeIsEvaluatedWithTheEvaluatorOfTheFleet(t *testing.T) {
	t.Parallel()

	var commands []string
	repo := &Repo{run: func(name string, args ...string) ([]byte, error) {
		line := name + " " + strings.Join(args, " ")
		switch {
		case strings.Contains(line, "defaults.deploy.evaluator"):
			return []byte(evaluatorIets), nil
		case strings.Contains(line, "shipPublicFiles"):
			commands = append(commands, line)

			return []byte(`{"eve": {"ssh-ca@public": "/nix/store/x-source/ssh-ca.pub"}, "eva": {}}`), nil
		}
		commands = append(commands, line)

		return []byte("{}"), nil
	}}
	pinned, err := repo.Pinned([]string{"eve"})
	if err != nil {
		t.Fatal(err)
	}
	if len(pinned) != 1 || pinned["eve"]["ssh-ca@public"] != "/nix/store/x-source/ssh-ca.pub" {
		t.Errorf("pinned: %v", pinned)
	}
	if _, err := repo.InstallFiles(Host{Name: "eve"}); err != nil {
		t.Fatal(err)
	}
	want := "iets eval --json --strict .#shipPublicFiles\n" +
		"iets eval --json --strict .#nixosConfigurations.eve.config.ship.installFiles"
	if got := strings.Join(commands, "\n"); got != want {
		t.Errorf("got:\n%s", got)
	}
}

func TestSecretsAreReadAtTheSameTimeAndKeepTheirOrder(t *testing.T) {
	t.Parallel()

	// Every read waits until the other one runs as well.
	var both sync.WaitGroup
	both.Add(2)
	repo := &Repo{run: func(name string, args ...string) ([]byte, error) {
		if name != "/apps/bin/bunker" {
			return []byte("/apps\n"), nil
		}
		both.Done()
		both.Wait()
		if args[len(args)-1] == "absent" {
			return nil, errors.New("denied")
		}

		return []byte(args[len(args)-1]), nil
	}}
	got := repo.Secrets([]secretRef{{"public", "a"}, {"public", "absent"}})
	if string(got[0].value) != "a" || got[0].err != nil || got[1].err == nil {
		t.Errorf("got %+v", got)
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

func flakeWithInput(t *testing.T, locked string) flakeSource {
	t.Helper()

	var flake flakeSource
	metadata := `{"path": "/nix/store/x-source", "locks": {"nodes": {"input": {"locked": ` + locked + `}, "root": {}}}}`
	if err := json.Unmarshal([]byte(metadata), &flake); err != nil {
		t.Fatal(err)
	}

	return flake
}

func joinSteps(steps []deployStep) string {
	lines := make([]string, len(steps))
	for i, step := range steps {
		lines[i] = strings.Join(step.argv, " ")
	}

	return strings.Join(lines, "\n")
}

func TestBuildSteps(t *testing.T) {
	t.Setenv(sshOptions, "")

	const (
		attr        = "nixosConfigurations.eva.config.system.build.toplevel"
		build       = "nix build --no-link --print-out-paths "
		remoteBuild = "ssh root@eve.i " + build + "/nix/store/x-source#" + attr
		archive     = "nix flake archive --to ssh-ng://root@eve.i .\n" + remoteBuild
		certificate = "client-cert=/certs/client.crt&client-key=/certs/client.key"
	)
	fetchable := flakeWithInput(t, `{"type": "github"}`)
	local := flakeWithInput(t, `{"type": "git", "url": "file:///home/me/x"}`)
	for _, c := range []struct {
		deploy    Deploy
		evaluator string
		flake     flakeSource
		want      string
	}{
		{Deploy{}, evaluatorNix, fetchable, build + ".#" + attr},
		{Deploy{}, evaluatorIets, fetchable, "iets build --builder daemon .#" + attr},
		{
			Deploy{BuildOn: "root@eve.i"},
			evaluatorNix,
			fetchable,
			build + "--store ssh-ng://root@eve.i --eval-store auto .#" + attr,
		},
		{
			Deploy{BuildOn: "root@eve.i"},
			evaluatorIets,
			fetchable,
			"iets build --builder ssh-ng://root@eve.i .#" + attr,
		},
		{
			Deploy{BuildOn: "root@eve.i", Store: "grpc://eve:1"},
			evaluatorNix,
			fetchable,
			build + "--store grpc://eve:1 --eval-store auto .#" + attr,
		},
		{
			Deploy{BuildOn: "root@eve.i", Store: "grpc://eve:1"},
			evaluatorIets,
			fetchable,
			"iets build --builder grpc://eve:1?" + certificate + " .#" + attr,
		},
		{
			Deploy{BuildOn: "root@eve.i", Store: "grpc://eve:1?system=x"},
			evaluatorIets,
			fetchable,
			"iets build --builder grpc://eve:1?system=x&" + certificate + " .#" + attr,
		},
		{
			Deploy{BuildOn: "root@eve.i", Store: "grpc://eve:1?client-cert=/a&client-key=/b"},
			evaluatorIets,
			fetchable,
			"iets build --builder grpc://eve:1?client-cert=/a&client-key=/b .#" + attr,
		},
		{
			Deploy{BuildOn: "root@eve.i", Send: sendFlake, Store: "grpc://eve:1"},
			evaluatorIets,
			fetchable,
			"nix copy --no-check-sigs --to grpc://eve:1 /nix/store/x-source\n" +
				"ssh root@eve.i iets build --builder daemon /nix/store/x-source#" + attr,
		},
		{Deploy{BuildOn: "root@eve.i", Send: sendFlake}, evaluatorNix, local, archive},
		{Deploy{BuildOn: "root@eve.i", Send: sendArchive}, evaluatorNix, fetchable, archive},
	} {
		b := builder{flake: c.flake, certificates: "/certs"}
		c.deploy.Evaluator = c.evaluator
		got := joinSteps(b.steps(Host{Name: "eva", Deploy: c.deploy}))
		if got != c.want {
			t.Errorf("%+v with %s:\n%s\nwant\n%s", c.deploy, c.evaluator, got, c.want)
		}
	}
}

func TestEvaluatorOfTheCommandLineGoesFirst(t *testing.T) {
	t.Parallel()

	const attr = ".#nixosConfigurations.eva.config.system.build.toplevel"
	for _, c := range []struct{ flag, host, want string }{
		{"", "", "nix build --no-link --print-out-paths " + attr},
		{"", evaluatorIets, "iets build --builder daemon " + attr},
		{evaluatorIets, evaluatorNix, "iets build --builder daemon " + attr},
		{evaluatorNix, evaluatorIets, "nix build --no-link --print-out-paths " + attr},
	} {
		host := Host{Name: "eva", Deploy: Deploy{Evaluator: c.host}}
		if got := joinSteps(builder{evaluator: c.flag}.steps(host)); got != c.want {
			t.Errorf("--evaluator %q, deploy.evaluator %q: %s", c.flag, c.host, got)
		}
	}
}

func TestDeployCheck(t *testing.T) {
	t.Parallel()

	for _, c := range []struct {
		deploy Deploy
		ok     bool
	}{
		{Deploy{}, true},
		{Deploy{BuildOn: "root@eve.i", Send: sendArchive, Store: "grpc://eve:1"}, true},
		{Deploy{BuildOn: "root@eve.i", Send: "rsync"}, false},
		{Deploy{Send: sendFlake}, false},
		{Deploy{Store: "grpc://eve:1"}, false},
		{Deploy{ForwardAgent: true}, false},
		{Deploy{Evaluator: evaluatorNix}, true},
		{Deploy{Evaluator: "lix"}, false},
	} {
		if err := c.deploy.check(); (err == nil) != c.ok {
			t.Errorf("%+v: %v", c.deploy, err)
		}
	}
}

func TestActivateSteps(t *testing.T) {
	t.Setenv(sshOptions, "-p 22")

	const (
		system   = "/nix/store/s"
		send     = "nix copy --no-check-sigs --to ssh-ng://root@eva.i " + system + "\n"
		activate = "ssh -p 22 root@eva.i " + system + "/sw/bin/nixos-rebuild boot --store-path " + system
	)
	for buildOn, want := range map[string]string{
		"":           send + activate,
		"root@eva.i": activate,
		"root@eve.i": "ssh -p 22 root@eve.i " + send + activate,
	} {
		host := Host{Name: "eva", Deploy: Deploy{Target: "root@eva.i", BuildOn: buildOn}}
		if got := joinSteps(activateSteps(host, "boot", system)); got != want {
			t.Errorf("built on %q:\n%s\nwant\n%s", buildOn, got, want)
		}
	}

	forwarding := Host{Name: "eva", Deploy: Deploy{Target: "root@eva.i", BuildOn: "root@eve.i", ForwardAgent: true}}
	if got := activateSteps(forwarding, "boot", system)[0]; strings.Join(got.argv[:5], " ") != "ssh -p 22 -A root@eve.i" ||
		got.phase != "copying to root@eva.i" {
		t.Error(got)
	}
}

func TestHostMachines(t *testing.T) {
	t.Parallel()

	for buildOn, want := range map[string]string{
		"":           "root@eva.i",
		"root@eva.i": "root@eva.i",
		"root@eve.i": "root@eve.i root@eva.i",
	} {
		host := Host{Deploy: Deploy{Target: "root@eva.i", BuildOn: buildOn}}
		if got := strings.Join(host.machines(), " "); got != want {
			t.Errorf("built on %q: %s", buildOn, got)
		}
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

func TestTaskOutputSkipsNoise(t *testing.T) {
	t.Parallel()

	b := &board{}
	task := &task{}
	_, _ = b.output(task).Write([]byte("building x\nUsing saved setting for 'a = b' from ~/x.json.\n" +
		"warning: setting 'plugin-files' is ignored: iets loads no plugins\n"))
	if task.last != "building x" {
		t.Errorf("got %q", task.last)
	}
}

func TestBoardTellsSkippedFromFailed(t *testing.T) {
	t.Parallel()

	b := &board{verbose: true}
	unreachable, broken, fine := &task{}, &task{}, &task{}
	b.finish(unreachable, "", unreachableError{"root@eva.i"})
	b.finish(broken, "", errors.New("exit status 1"))
	b.finish(fine, "reboot needed", nil)
	if unreachable.state != skipped || unreachable.note != "no ssh connection to root@eva.i" {
		t.Errorf("%+v", unreachable)
	}
	if broken.state != failed || fine.state != succeeded || fine.note != "reboot needed" {
		t.Errorf("%+v %+v", broken, fine)
	}
}

func TestExcerptPutsTheErrorBeforeItsTrace(t *testing.T) {
	t.Parallel()

	log := "building\nerror: attribute 'x' missing\n       at /nix/store/a.nix:1:2:\n" +
		strings.Repeat("… while evaluating\n", 5) + "last line\n"
	want := "error: attribute 'x' missing\n       at /nix/store/a.nix:1:2:\n…\n… while evaluating\nlast line"
	if got := excerpt(log, 2); got != want {
		t.Errorf("got %q", got)
	}
	if got := excerpt("a\nerror: b\nc\n", 2); got != "error: b\nc" {
		t.Errorf("got %q", got)
	}
}

func TestLogDirKeepsTheLastRuns(t *testing.T) {
	home := t.TempDir()
	t.Setenv("XDG_CACHE_HOME", filepath.Join(home, ".cache"))
	t.Setenv("HOME", home)
	// macOS keeps its caches elsewhere.
	cache, err := os.UserCacheDir()
	if err != nil {
		t.Fatal(err)
	}

	runs := filepath.Join(cache, "ship", "runs")
	for i := range keptRuns + 5 {
		if err := os.MkdirAll(filepath.Join(runs, fmt.Sprintf("20000101-0000%02d-1", i)), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	dir, err := logDir()
	if err != nil {
		t.Fatal(err)
	}
	entries, err := os.ReadDir(runs)
	if err != nil {
		t.Fatal(err)
	}
	if len(entries) != keptRuns || entries[0].Name() != "20000101-000006-1" {
		t.Errorf("%d runs, oldest %s", len(entries), entries[0].Name())
	}
	latest, err := filepath.EvalSymlinks(filepath.Join(cache, "ship", "latest"))
	if resolved, _ := filepath.EvalSymlinks(dir); err != nil || latest != resolved {
		t.Errorf("latest is %s, not %s: %v", latest, dir, err)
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

func TestDarwinIsBuiltHereAndActivatedByItsSystem(t *testing.T) {
	t.Setenv(sshOptions, "-p 2222")

	const system = "/nix/store/abc-darwin-system"
	evo := Host{Name: "evo", Darwin: true, Deploy: Deploy{Target: "root@evo.r"}}
	got := joinSteps(append(builder{evaluator: evaluatorNix}.steps(evo), activateSteps(evo, "switch", system)...))
	want := "nix build --no-link --print-out-paths .#darwinConfigurations.evo.system\n" +
		"nix copy --no-check-sigs --to ssh-ng://root@evo.r?remote-program=/run/current-system/sw/bin/nix-daemon " +
		system + "\n" +
		"ssh -p 2222 root@evo.r " + system + "/sw/bin/nix-env -p /nix/var/nix/profiles/system --set " + system +
		" && " + system + "/activate"
	if got != want {
		t.Errorf("got\n%s\nwant\n%s", got, want)
	}
}

func TestUpdateRefusesOtherActionsOnDarwin(t *testing.T) {
	t.Parallel()

	err := checkUpdate([]Host{{Name: "eve"}, {Name: "evo", Darwin: true}}, "boot")
	if err == nil || !strings.Contains(err.Error(), "evo") {
		t.Errorf("%v", err)
	}
	if err := checkUpdate([]Host{{Name: "evo", Darwin: true}}, "switch"); err != nil {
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
