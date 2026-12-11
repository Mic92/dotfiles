package main

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"sort"
	"strings"
	"sync"
)

// Repo is the checkout of the flake that describes the hosts.
type Repo struct {
	dir string
	// run executes a command and returns its stdout. Tests replace it.
	run func(name string, args ...string) ([]byte, error)

	apps    sync.Once
	appsDir string
	errApps error

	evaluatorOnce  sync.Once
	fleetEvaluator string
	errEvaluator   error
}

type Host struct {
	Name string `json:"-"`
	// Darwin hosts run nix-darwin instead of NixOS.
	Darwin bool     `json:"-"`
	Tags   []string `json:"tags"`
	Deploy Deploy   `json:"deploy"`
}

type Deploy struct {
	// Target is the ssh destination of the host.
	Target string `json:"target"`
	// BuildOn is the ssh destination of the machine that builds the
	// system. Empty means this machine.
	BuildOn string `json:"buildOn"`
	// Evaluator is the program that evaluates the system, nix or iets.
	// Empty means nix.
	Evaluator string `json:"evaluator"`
	// Send is what BuildOn gets: the derivations that this machine
	// evaluated, the flake to evaluate itself, or the flake with all
	// its inputs. A flake with inputs that only exist here is always
	// sent with them.
	Send string `json:"send"`
	// Store is the store of BuildOn that receives it, for one that is
	// not reached over ssh.
	Store string `json:"store"`
	// ForwardAgent lets BuildOn reach the target with the keys of our
	// ssh agent when it sends the system there. Without it BuildOn
	// needs a key of its own that the target accepts.
	ForwardAgent bool `json:"forwardAgent"`
	// Explicit hosts are only updated when they are named.
	Explicit bool `json:"explicit"`
}

// InstallFile is a secret that has to be on the disk of a host.
type InstallFile struct {
	Group string `json:"group"`
	Name  string `json:"name"`
	Mode  string `json:"mode"`
	// Unpack says that the secret is a tar archive, and the path is the
	// directory to unpack it in.
	Unpack bool `json:"unpack"`
}

// command is a program that runs until it ends or the user interrupts.
func command(name string, args ...string) *exec.Cmd {
	return exec.CommandContext(context.Background(), name, args...)
}

func openRepo(dir string) (*Repo, error) {
	if dir == "" {
		wd, err := os.Getwd()
		if err != nil {
			return nil, err
		}
		for dir = wd; ; dir = filepath.Dir(dir) {
			if _, err := os.Stat(filepath.Join(dir, "machines", "fleet.nix")); err == nil {
				break
			}
			if dir == filepath.Dir(dir) {
				return nil, fmt.Errorf("no machines/fleet.nix found above %s", wd)
			}
		}
	}

	return &Repo{dir: dir, run: func(name string, args ...string) ([]byte, error) {
		cmd := command(name, args...)
		cmd.Dir = dir
		var stderr bytes.Buffer
		cmd.Stderr = &stderr
		out, err := cmd.Output()
		if err != nil {
			return nil, fmt.Errorf("%s: %w\n%s", name, err, bytes.TrimSpace(stderr.Bytes()))
		}

		return out, nil
	}}, nil
}

func (r *Repo) Hosts() ([]Host, error) {
	out, err := r.run("nix", "eval", "--json", "--file", "machines/fleet.nix",
		"--apply", `fleet:
let
  withDefaults = builtins.mapAttrs (
    _: host: host // { deploy = (fleet.defaults.deploy or { }) // host.deploy; }
  );
in
{
  hosts = withDefaults fleet.hosts;
  darwinHosts = withDefaults (fleet.darwinHosts or { });
}`)
	if err != nil {
		return nil, err
	}
	var fleet struct {
		Hosts       map[string]Host `json:"hosts"`
		DarwinHosts map[string]Host `json:"darwinHosts"`
	}
	if err := json.Unmarshal(out, &fleet); err != nil {
		return nil, fmt.Errorf("machines/fleet.nix: %w", err)
	}
	hosts := make([]Host, 0, len(fleet.Hosts)+len(fleet.DarwinHosts))
	for name, host := range fleet.Hosts {
		host.Name = name
		hosts = append(hosts, host)
	}
	for name, host := range fleet.DarwinHosts {
		host.Name, host.Darwin = name, true
		hosts = append(hosts, host)
	}
	sort.Slice(hosts, func(i, j int) bool { return hosts[i].Name < hosts[j].Name })

	return hosts, nil
}

func (r *Repo) Host(name string) (Host, error) {
	hosts, err := r.Hosts()
	if err != nil {
		return Host{}, err
	}
	for _, host := range hosts {
		if host.Name == name {
			return host, nil
		}
	}

	return Host{}, fmt.Errorf("no host %q in machines/fleet.nix", name)
}

// Select returns the named hosts, or the hosts with the tag, or every
// host that is not explicit.
func Select(hosts []Host, names []string, tag string) ([]Host, error) {
	if len(names) > 0 && tag != "" {
		return nil, errors.New("give either hosts or --tag")
	}
	var selected []Host
	for _, name := range names {
		i := slices.IndexFunc(hosts, func(h Host) bool { return h.Name == name })
		if i < 0 {
			return nil, fmt.Errorf("no host %q in machines/fleet.nix", name)
		}
		selected = append(selected, hosts[i])
	}
	if len(names) == 0 {
		for _, host := range hosts {
			if tag != "" && slices.Contains(host.Tags, tag) || tag == "" && !host.Deploy.Explicit {
				selected = append(selected, host)
			}
		}
	}
	if len(selected) == 0 {
		return nil, errors.New("no host selected")
	}

	return selected, nil
}

// BunkerHost is the host that runs the secret bunker.
func (r *Repo) BunkerHost() (string, error) {
	out, err := r.run("nix", "eval", "--raw", "--file", "machines/fleet.nix", "bunker")

	return string(out), err
}

func (r *Repo) InstallFiles(host Host) (map[string]InstallFile, error) {
	configurations := "nixosConfigurations"
	if host.Darwin {
		configurations = "darwinConfigurations"
	}
	out, err := r.eval(configurations + "." + host.Name + ".config.ship.installFiles")
	if err != nil {
		return nil, err
	}
	var files map[string]InstallFile
	if err := json.Unmarshal(out, &files); err != nil {
		return nil, fmt.Errorf("ship.installFiles of %s: %w", host.Name, err)
	}

	return files, nil
}

// Programs of the flake that reach its bunker.
const (
	// appApply brings the bunker in line with the secrets of the flake.
	appApply = "bunker-apply"
	// appClient is the client, which knows where the bunker is.
	appClient = "bunker"
)

// Secret reads a secret with the client of the flake.
func (r *Repo) Secret(group, name string) ([]byte, error) {
	client, err := r.app(appClient)
	if err != nil {
		return nil, err
	}

	return r.run(client, "get", "--quiet", "--group", group, "--name", name)
}

type secretRef struct{ group, name string }

type secretValue struct {
	value []byte
	err   error
}

// Secrets reads several secrets at the same time, because every read
// connects to the bunker anew. The values are in the order of refs.
func (r *Repo) Secrets(refs []secretRef) []secretValue {
	values := make([]secretValue, len(refs))
	limit := make(chan struct{}, 8)

	var reads sync.WaitGroup
	for i, ref := range refs {
		reads.Go(func() {
			limit <- struct{}{}
			defer func() { <-limit }()

			values[i].value, values[i].err = r.Secret(ref.group, ref.name)
		})
	}
	reads.Wait()

	return values
}

// evaluator is the one that the fleet sets for its systems. What ship
// itself asks the flake goes through it as well, because iets is several
// times quicker at it.
func (r *Repo) evaluator() (string, error) {
	r.evaluatorOnce.Do(func() {
		var out []byte
		out, r.errEvaluator = r.run("nix", "eval", "--raw", "--file", "machines/fleet.nix",
			"--apply", `fleet: fleet.defaults.deploy.evaluator or "nix"`)
		r.fleetEvaluator = string(out)
	})

	return r.fleetEvaluator, r.errEvaluator
}

// eval returns an attribute of the flake as JSON.
func (r *Repo) eval(attr string) ([]byte, error) {
	evaluator, err := r.evaluator()
	if err != nil {
		return nil, err
	}
	if evaluator == evaluatorIets {
		return r.run("iets", "eval", "--json", "--strict", ".#"+attr)
	}

	return r.run("nix", "eval", "--json", ".#"+attr)
}

// build returns the store paths of packages of the flake.
func (r *Repo) build(packages ...string) ([]string, error) {
	evaluator, err := r.evaluator()
	if err != nil {
		return nil, err
	}
	installables := make([]string, len(packages))
	for i, name := range packages {
		installables[i] = ".#" + name
	}
	argv := nixBuild(installables...)
	if evaluator == evaluatorIets {
		argv = append([]string{"iets", "build", "--builder", "daemon"}, installables...)
	}
	out, err := r.run(argv[0], argv[1:]...)

	return strings.Fields(string(out)), err
}

// app returns a program of the flake that reaches its bunker. They are
// built once for a command, because evaluating them takes seconds.
func (r *Repo) app(name string) (string, error) {
	r.apps.Do(func() {
		var paths []string
		paths, r.errApps = r.build("bunker-apps")
		if r.errApps == nil && len(paths) != 1 {
			r.errApps = fmt.Errorf("bunker-apps: expected one path, got %q", paths)
		}
		if r.errApps == nil {
			r.appsDir = paths[0]
		}
	})

	return filepath.Join(r.appsDir, "bin", name), r.errApps
}
