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
	"time"
)

type updateOptions struct {
	tag       string
	action    string
	evaluator string
	verbose   bool
}

var actions = []string{"switch", "boot", "test", "dry-activate"}

// Evaluating a host takes up to a few gigabytes of memory, so only this
// many are evaluated on this machine at once.
const parallelEvaluations = 3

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
	prepareSecrets(r, hosts)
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
	slots := make(chan struct{}, parallelEvaluations)
	var wg sync.WaitGroup
	for i, host := range hosts {
		wg.Go(func() {
			t := b.tasks[i]
			if errs[i] = host.reachable(unreachable); errs[i] != nil {
				b.finish(t, "", errs[i])

				return
			}
			if !host.Deploy.evaluatesRemotely() {
				slots <- struct{}{}
				defer func() { <-slots }()
			}
			b.start(t)
			var note string
			note, errs[i] = rebuild(r, host, build, opts.action, logPath(logs, host), b, t)
			b.finish(t, note, errs[i])
		})
	}
	wg.Wait()
	b.close()

	var failed, skipped []string
	for i, host := range hosts {
		if _, unreachable := errors.AsType[unreachableError](errs[i]); unreachable {
			skipped = append(skipped, host.Name)

			continue
		}
		if errs[i] == nil {
			continue
		}
		failed = append(failed, host.Name)
		log := logPath(logs, host)
		fmt.Fprintln(out, "\n"+styleFail.Render("✗ "+host.Name)+styleDim.Render("  "+log))

		content, err := os.ReadFile(log)
		if err != nil {
			return err
		}

		if !opts.verbose {
			fmt.Fprintln(out, excerpt(string(content), 20))
		}

		if advice := advice(string(content)); advice != "" {
			fmt.Fprintln(out, styleFail.Render("! ")+advice)
		}
	}
	if updated := len(hosts) - len(failed) - len(skipped); updated > 0 {
		done(count(updated, "host") + " up to date")
	}
	if len(skipped) > 0 {
		fmt.Fprintln(out, styleWarn.Render("– ")+"skipped "+strings.Join(skipped, ", "))
	}
	if len(failed)+len(skipped) > 0 {
		return silentError{errors.New("update failed")}
	}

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
// the commands goes to the log and to the task. It returns what there is
// to say about a host that was updated.
func rebuild(
	r *Repo, host Host, builder builder, action, logPath string, board *board, task *task,
) (string, error) {
	log, err := os.Create(logPath)
	if err != nil {
		return "", err
	}
	defer log.Close()
	output := io.MultiWriter(log, board.output(task))
	run := func(stdout io.Writer, argv []string) error {
		cmd := command(argv[0], argv[1:]...)
		cmd.Dir = r.dir
		cmd.Stdout, cmd.Stderr = stdout, output

		return cmd.Run()
	}

	// The last step of the build prints the system, the others progress.
	var system bytes.Buffer
	build := builder.steps(host)
	for i, step := range build {
		board.phase(task, step.phase)
		stdout := output
		if i == len(build)-1 {
			stdout = &system
		}
		if err := run(stdout, step.argv); err != nil {
			return "", err
		}
	}
	path := strings.TrimSpace(system.String())
	for _, step := range activateSteps(host, action, path) {
		board.phase(task, step.phase)
		if err := run(output, step.argv); err != nil {
			return "", err
		}
	}
	if host.Darwin || action == "dry-activate" {
		return "", nil
	}
	// A host that does not answer this was updated all the same.
	var booted bytes.Buffer
	if run(&booted, rebootCheck(host, path)) == nil && booted.Len() > 0 {
		return "reboot needed", nil
	}

	return "", nil
}

// keptRuns is how many runs keep their logs.
const keptRuns = 20

// logDir makes the directory for the logs of this run and removes the
// ones of old runs. `latest` points to it.
func logDir() (string, error) {
	cache, err := os.UserCacheDir()
	if err != nil {
		return "", err
	}
	runs := filepath.Join(cache, "ship", "runs")
	if err := os.MkdirAll(runs, 0o755); err != nil {
		return "", err
	}
	// The process id tells runs apart that start in the same second.
	name := fmt.Sprintf("%s-%d", time.Now().Format("20060102-150405"), os.Getpid())
	dir := filepath.Join(runs, name)
	if err := os.Mkdir(dir, 0o755); err != nil {
		return "", err
	}
	latest := filepath.Join(cache, "ship", "latest")
	_ = os.Remove(latest)
	_ = os.Symlink(filepath.Join("runs", name), latest)

	// The names sort by time.
	entries, err := os.ReadDir(runs)
	if err != nil {
		return "", err
	}
	for _, old := range entries[:max(0, len(entries)-keptRuns)] {
		_ = os.RemoveAll(filepath.Join(runs, old.Name()))
	}

	return dir, nil
}

func logPath(logs string, host Host) string { return filepath.Join(logs, host.Name+".log") }

// advice names what to do about a failure that ship knows.
func advice(log string) string {
	if strings.Contains(log, "Pre-switch check 'bunker-pinned' failed") {
		return "A public file of this repository differs from the bunker. " +
			"Run `ship secrets apply --write-public` and commit."
	}

	return ""
}
