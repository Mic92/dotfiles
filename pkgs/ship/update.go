package main

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
	"os/signal"
	"path/filepath"
	"slices"
	"strings"
	"sync"
	"syscall"
)

type updateOptions struct {
	tag       string
	action    string
	evaluator string
	verbose   bool
}

var actions = []string{"switch", "boot", "test", "dry-activate"}

// A host is evaluated on this machine unless its build machine does it,
// which takes up to a few gigabytes of memory per host.
const parallelUpdates = 3

func update(r *Repo, names []string, opts updateOptions) error {
	if !slices.Contains(actions, opts.action) {
		return fmt.Errorf("--action must be one of %s", strings.Join(actions, ", "))
	}
	if opts.evaluator != "" && !slices.Contains(evaluators, opts.evaluator) {
		return fmt.Errorf("--evaluator must be one of %s", strings.Join(evaluators, ", "))
	}
	all, err := r.Hosts()
	if err != nil {
		return err
	}
	hosts, err := Select(all, names, opts.tag)
	if err != nil {
		return err
	}
	if err := checkUpdate(hosts, opts.action); err != nil {
		return err
	}
	logs, err := logDir()
	if err != nil {
		return err
	}

	var machines, forwarding []string
	for _, host := range hosts {
		machines = append(machines, host.machines()...)
		if host.Deploy.ForwardAgent {
			forwarding = append(forwarding, host.Deploy.BuildOn)
		}
	}
	slices.Sort(machines)
	machines = slices.Compact(machines)
	connections, err := shareConnections()
	if err != nil {
		return err
	}
	defer disconnect(connections, machines)

	// The connections open while the bunker is compared.
	connecting, err := connect(machines, forwarding)
	if err != nil {
		return err
	}
	// A signal ends us without the deferred calls.
	ended := make(chan os.Signal, 1)
	signal.Notify(ended, syscall.SIGINT, syscall.SIGTERM, syscall.SIGHUP)
	go func() {
		<-ended
		connecting.restoreTerminal()
		disconnect(connections, machines)
		os.Exit(1)
	}()
	warnMissing(r, hosts)
	unreachable := connecting.attach()

	build := builder{evaluator: opts.evaluator, certificates: grpcCertificates()}
	if slices.ContainsFunc(hosts, func(h Host) bool { return h.Deploy.evaluatesRemotely() }) {
		if build.flake, err = r.flakeSource(); err != nil {
			return err
		}
	}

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
			// A host that cannot be reached fails at once.
			if host.missing(unreachable) == "" {
				slots <- struct{}{}
				defer func() { <-slots }()
			}
			t := b.tasks[i]
			b.start(t)
			errs[i] = rebuild(r, host, build, unreachable, opts.action,
				filepath.Join(logs, host.Name+".log"), b.output(t))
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

// checkUpdate refuses what a host cannot do before any host is touched.
func checkUpdate(hosts []Host, action string) error {
	for _, host := range hosts {
		// nix-darwin has no boot loader entry to prepare and no dry
		// run of the activation.
		if host.Darwin && action != "switch" {
			return fmt.Errorf("%s runs macOS, which only knows --action switch", host.Name)
		}
		if err := host.Deploy.check(); err != nil {
			return fmt.Errorf("%s: %w", host.Name, err)
		}
	}

	return nil
}

// rebuild builds the system of a host and activates it. The output of
// the commands goes to the log and to progress.
func rebuild(
	r *Repo, host Host, builder builder, unreachable []string, action, logPath string, progress io.Writer,
) error {
	log, err := os.Create(logPath)
	if err != nil {
		return err
	}
	defer log.Close()
	output := io.MultiWriter(log, progress)
	if machine := host.missing(unreachable); machine != "" {
		fmt.Fprintln(output, "no ssh connection to "+machine)

		return errors.New("unreachable")
	}
	run := func(stdout io.Writer, argv []string) error {
		cmd := command(argv[0], argv[1:]...)
		cmd.Dir = r.dir
		cmd.Stdout, cmd.Stderr = stdout, output

		return cmd.Run()
	}

	build := builder.steps(host)
	last := len(build) - 1
	for _, step := range build[:last] {
		if err := run(output, step); err != nil {
			return err
		}
	}
	var system bytes.Buffer
	if err := run(&system, build[last]); err != nil {
		return err
	}
	for _, step := range activateSteps(host, action, strings.TrimSpace(system.String())) {
		if err := run(output, step); err != nil {
			return err
		}
	}

	return nil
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
