package main

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"slices"
	"sort"
	"strings"
)

// compare returns, per host, the secrets that its units load, and what
// the bunker lacks of the secrets of this repository.
func (r *Repo) compare() (map[string][]string, applyReport, error) {
	var report applyReport

	// The outline has no scripts. With them, the packages of all
	// generators are evaluated, which takes several seconds.
	paths, err := r.build("bunker-needs", "bunker-outline")
	if err != nil {
		return nil, report, err
	}

	if len(paths) != 2 {
		return nil, report, fmt.Errorf("expected two paths, got %q", paths)
	}
	// Not every evaluator prints them in the order they were asked for.
	if strings.HasSuffix(paths[0], "-secrets.json") {
		slices.Reverse(paths)
	}

	content, err := os.ReadFile(paths[0])
	if err != nil {
		return nil, report, err
	}

	var needs map[string][]string
	if err := json.Unmarshal(content, &needs); err != nil {
		return nil, report, err
	}

	cli, err := r.cli()
	if err != nil {
		return nil, report, err
	}

	report, err = runApply(r, cli, "apply", "--file", paths[1], "--no-prompt", "--json", "--dry-run")

	return needs, report, err
}

// applyReport is what `apply --json` prints. After a dry run, Generated
// are the secrets that a run would generate.
type applyReport struct {
	Generated []string `json:"generated"`
	// Waiting are secrets that `apply` makes once the missing ones that
	// they need are stored.
	Waiting []struct {
		Secret string   `json:"secret"`
		Needs  []string `json:"needs"`
	} `json:"waiting"`
	// Missing are secrets that a person has to store.
	Missing []string `json:"missing"`
	Failed  []string `json:"failed"`
}

// apply runs `apply` of the flake. A run that could not do everything
// still prints its report, so only a run without one is an error.
func (r *Repo) apply(args ...string) (applyReport, error) {
	program, err := r.app(appApply)
	if err != nil {
		return applyReport{}, err
	}

	return runApply(r, program, append([]string{"--no-prompt", "--json"}, args...)...)
}

func runApply(r *Repo, name string, args ...string) (applyReport, error) {
	var report applyReport

	var stdout, stderr bytes.Buffer

	cmd := command(name, args...)
	cmd.Dir = r.dir
	cmd.Stdout, cmd.Stderr = &stdout, &stderr

	err := cmd.Run()
	if json.Unmarshal(stdout.Bytes(), &report) != nil {
		return report, fmt.Errorf("apply: %w\n%s", err, lastLines(stderr.String(), 15))
	}

	return report, nil
}

type hostStatus struct {
	host     string
	total    int
	generate []string
	// waiting are secrets that `apply` makes once a missing one is stored.
	waiting []string
	missing []string
	failed  []string
}

func (s hostStatus) lacking() int {
	return len(s.generate) + len(s.waiting) + len(s.missing) + len(s.failed)
}

// statusOf picks from the report what the host needs. A missing secret
// that one of its secrets waits for counts as well.
func statusOf(host string, needs []string, report applyReport) hostStatus {
	status := hostStatus{host: host, total: len(needs)}
	missing := map[string]bool{}

	for _, path := range needs {
		switch {
		case slices.Contains(report.Missing, path):
			missing[path] = true
		case slices.Contains(report.Failed, path):
			status.failed = append(status.failed, path)
		case slices.Contains(report.Generated, path):
			status.generate = append(status.generate, path)
		}

		for _, waiting := range report.Waiting {
			if waiting.Secret == path {
				status.waiting = append(status.waiting, path)

				for _, needed := range waiting.Needs {
					missing[needed] = true
				}
			}
		}
	}

	for path := range missing {
		status.missing = append(status.missing, path)
	}

	sort.Strings(status.missing)

	return status
}

// statuses asks the bunker what is missing and sorts it by host.
func statuses(r *Repo, hosts []Host) ([]hostStatus, error) {
	var needs map[string][]string

	var report applyReport

	err := step("Comparing the bunker with the secrets of this repository", func() error {
		var err error
		needs, report, err = r.compare()

		return err
	})
	if err != nil {
		return nil, err
	}

	all := make([]hostStatus, len(hosts))
	for i, host := range hosts {
		all[i] = statusOf(host.Name, needs[host.Name], report)
	}

	return all, nil
}

func status(r *Repo, names []string) error {
	hosts, err := r.Hosts()
	if err != nil {
		return err
	}
	if len(names) > 0 {
		if hosts, err = Select(hosts, names, ""); err != nil {
			return err
		}
	}
	all, err := statuses(r, hosts)
	if err != nil {
		return err
	}
	printStatuses(all, len(names) > 0)

	for _, s := range all {
		if s.lacking() > 0 {
			if len(names) == 0 {
				fmt.Println(styleDim.Render("\n`ship secrets status HOST` names the secrets."))
			}

			return silentError{errors.New("secrets are missing")}
		}
	}

	return nil
}

func printStatuses(all []hostStatus, details bool) {
	nameWidth := 0
	for _, s := range all {
		nameWidth = max(nameWidth, len(s.host))
	}
	for _, s := range all {
		mark, summary := styleOK.Render("✓"), styleDim.Render("all there")
		if s.lacking() > 0 {
			var parts []string
			for _, part := range []struct {
				paths []string
				text  string
			}{
				{s.generate, "to generate"},
				{s.missing, "to store by hand"},
				{s.waiting, "wait for those"},
				{s.failed, "cannot be made"},
			} {
				if len(part.paths) > 0 {
					parts = append(parts, fmt.Sprintf("%d %s", len(part.paths), part.text))
				}
			}
			mark, summary = styleFail.Render("✗"), strings.Join(parts, ", ")
		}
		fmt.Printf("%s %s  %s  %s\n", mark, styleHost.Render(fmt.Sprintf("%-*s", nameWidth, s.host)),
			styleDim.Render(fmt.Sprintf("%3d secrets", s.total)), summary)
		if !details {
			continue
		}
		section := func(title string, paths []string, hint func(string) string) {
			if len(paths) == 0 {
				return
			}

			fmt.Printf("  %s\n", title)

			for _, path := range paths {
				fmt.Println(strings.TrimRight("    "+path+"  "+styleDim.Render(hint(path)), " "))
			}
		}
		none := func(string) string { return "" }

		section("Run `ship secrets apply` to generate", s.generate, none)
		section("Store by hand", s.missing, func(path string) string {
			group, name, _ := strings.Cut(path, "/")

			return "ship secrets put --group " + group + " --name " + name
		})
		section("Generated by `ship secrets apply` once those are stored", s.waiting, none)
		section("Cannot be made, a secret they need is missing", s.failed, none)
	}
}

// requireGenerated refuses to go on while `apply` has work left for a
// host. Secrets that a person has to store are only listed, because a
// host can be set up before all of its services have theirs.
func requireGenerated(r *Repo, host string) error {
	all, err := statuses(r, []Host{{Name: host}})
	if err != nil {
		return err
	}
	if s := all[0]; len(s.generate)+len(s.failed) > 0 {
		printStatuses(all, true)

		return silentError{errors.New("secrets are not generated")}
	} else if len(s.missing) > 0 {
		fmt.Fprintln(out, styleFail.Render("! ")+fmt.Sprintf("%d secrets of %s have to be stored by hand, see `ship secrets status %s`", len(s.missing), host, host))
	}

	return nil
}

// secretsForUpdate returns what the hosts still lack once apply has made
// what it can make. Without something to generate the bunker is left
// alone.
func secretsForUpdate(statuses func() ([]hostStatus, error), apply func() error) ([]hostStatus, error) {
	all, err := statuses()
	if err != nil || !slices.ContainsFunc(all, func(s hostStatus) bool { return len(s.generate) > 0 }) {
		return all, err
	}
	if err := apply(); err != nil {
		return all, err
	}

	return statuses()
}

// prepareSecrets generates the secrets that the hosts lack and says
// which are still missing. Their units wait for them, so this does not
// stop an update.
func prepareSecrets(r *Repo, hosts []Host) {
	var all []hostStatus
	err := r.withBunker(func() error {
		var err error
		all, err = secretsForUpdate(
			func() ([]hostStatus, error) { return statuses(r, hosts) },
			func() error {
				return step("Generating the secrets that the hosts lack", func() error {
					_, err := r.apply()

					return err
				})
			})

		return err
	})
	if err != nil {
		fmt.Fprintln(out, styleDim.Render(lastLines(err.Error(), 3)))
	}
	for _, s := range all {
		if s.lacking() > 0 {
			fmt.Fprintln(out, styleFail.Render("! ")+fmt.Sprintf("%s lacks %d secrets, see `ship secrets status %s`",
				s.host, s.lacking(), s.host))
		}
	}
}
