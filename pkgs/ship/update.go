package main

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync"
)

type updateOptions struct {
	tag     string
	action  string
	verbose bool
}

var actions = []string{"switch", "boot", "test", "dry-activate"}

// Each host is evaluated on this machine, which takes a few gigabytes of
// memory per host.
const parallelUpdates = 3

func rebuildArgs(host Host, action string) []string {
	args := []string{action, "--flake", ".#" + host.Name, "--target-host", host.Deploy.Target}
	if host.Deploy.BuildOn != "" {
		args = append(args, "--build-host", host.Deploy.BuildOn)
	}

	return args
}

func update(r *Repo, names []string, opts updateOptions) error {
	if !slices.Contains(actions, opts.action) {
		return fmt.Errorf("--action must be one of %s", strings.Join(actions, ", "))
	}
	all, err := r.Hosts()
	if err != nil {
		return err
	}
	hosts, err := Select(all, names, opts.tag)
	if err != nil {
		return err
	}
	if err := checkActions(hosts, opts.action); err != nil {
		return err
	}
	logs, err := logDir()
	if err != nil {
		return err
	}

	warnMissing(r, hosts)

	hostNames := make([]string, len(hosts))
	for i, host := range hosts {
		hostNames[i] = host.Name
	}
	headline(fmt.Sprintf("%s on %s", opts.action, strings.Join(hostNames, ", ")))

	b := newBoard(hostNames, opts.verbose)
	errs := make([]error, len(hosts))
	slots := make(chan struct{}, parallelUpdates)
	var wg sync.WaitGroup
	for i, host := range hosts {
		wg.Go(func() {
			slots <- struct{}{}
			defer func() { <-slots }()
			t := b.tasks[i]
			b.start(t)
			errs[i] = rebuild(r, host, opts.action, filepath.Join(logs, host.Name+".log"), b.output(t))
			b.finish(t, errs[i])
		})
	}
	wg.Wait()
	b.close()

	failures := 0
	for i, host := range hosts {
		if errs[i] == nil {
			continue
		}
		failures++
		log := filepath.Join(logs, host.Name+".log")
		fmt.Fprintln(out, "\n"+styleFail.Render("✗ "+host.Name)+styleDim.Render("  "+log))

		content, err := os.ReadFile(log)
		if err != nil {
			return err
		}

		if !opts.verbose {
			fmt.Fprintln(out, lastLines(string(content), 20))
		}

		if advice := advice(string(content)); advice != "" {
			fmt.Fprintln(out, styleFail.Render("! ")+advice)
		}
	}
	if failures > 0 {
		return silentError{errors.New("update failed")}
	}
	done(count(len(hosts), "host") + " up to date")

	return nil
}

// checkActions refuses what nix-darwin cannot do. It has no boot loader
// entry to prepare and no dry run of the activation.
func checkActions(hosts []Host, action string) error {
	for _, host := range hosts {
		if host.Darwin && action != "switch" {
			return fmt.Errorf("%s runs macOS, which only knows --action switch", host.Name)
		}
	}

	return nil
}

func rebuild(r *Repo, host Host, action, logPath string, progress io.Writer) error {
	log, err := os.Create(logPath)
	if err != nil {
		return err
	}
	defer log.Close()
	output := io.MultiWriter(log, progress)
	run := func(stdout io.Writer, argv ...string) error {
		cmd := command(argv[0], argv[1:]...)
		cmd.Dir = r.dir
		cmd.Stdout, cmd.Stderr = stdout, output

		return cmd.Run()
	}
	if !host.Darwin {
		return run(output, append([]string{"nixos-rebuild"}, rebuildArgs(host, action)...)...)
	}

	var system bytes.Buffer
	if err := run(&system, "nix", "build", "--no-link", "--print-out-paths",
		".#darwinConfigurations."+host.Name+".system"); err != nil {
		return err
	}
	for _, step := range darwinSwitch(host.Deploy.Target, strings.TrimSpace(system.String())) {
		if err := run(output, step...); err != nil {
			return err
		}
	}

	return nil
}

// darwinSwitch is what `darwin-rebuild switch` does with a system that
// was built on another machine. darwin-rebuild cannot do that itself.
func darwinSwitch(target, system string) [][]string {
	ssh := append([]string{"ssh"}, strings.Fields(os.Getenv("NIX_SSHOPTS"))...)

	return [][]string{
		// A shell that ssh starts on macOS has no nix in its PATH.
		{
			"nix", "copy", "--no-check-sigs", "--to",
			"ssh-ng://" + target + "?remote-program=/run/current-system/sw/bin/nix-daemon", system,
		},
		append(ssh, target,
			system+"/sw/bin/nix-env -p /nix/var/nix/profiles/system --set "+system+" && "+system+"/activate"),
	}
}

func logDir() (string, error) {
	cache, err := os.UserCacheDir()
	if err != nil {
		return "", err
	}
	dir := filepath.Join(cache, "ship")

	return dir, os.MkdirAll(dir, 0o755)
}

// advice names what to do about a failure that ship knows.
func advice(log string) string {
	if strings.Contains(log, "Pre-switch check 'bunker-pinned' failed") {
		return "A public file of this repository differs from the bunker. " +
			"Run `ship secrets apply --write-public` and commit."
	}

	return ""
}
