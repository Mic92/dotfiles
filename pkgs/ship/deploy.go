package main

import (
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
)

// What the machine that builds a system is sent.
const (
	// The derivations, which this machine evaluated.
	sendDerivations = "derivations"
	// The flake, which the build machine evaluates. It fetches the
	// inputs itself, unless one of them only exists here.
	sendFlake = "flake"
	// The flake with all its inputs.
	sendArchive = "archive"
)

var sends = []string{sendDerivations, sendFlake, sendArchive}

func (d Deploy) check() error {
	if d.BuildOn == "" && (d.Send != "" || d.Store != "" || d.ForwardAgent) {
		return errors.New("deploy.send, deploy.store and deploy.forwardAgent need deploy.buildOn")
	}
	if d.Evaluator != "" && !slices.Contains(evaluators, d.Evaluator) {
		return fmt.Errorf("deploy.evaluator is %q, want one of %s", d.Evaluator, strings.Join(evaluators, ", "))
	}
	if d.Send != "" && !slices.Contains(sends, d.Send) {
		return fmt.Errorf("deploy.send is %q, want one of %s", d.Send, strings.Join(sends, ", "))
	}

	return nil
}

// evaluatesRemotely says whether the build machine gets the flake
// instead of derivations.
func (d Deploy) evaluatesRemotely() bool {
	return d.Send == sendFlake || d.Send == sendArchive
}

// buildStore is the store of the build machine as this machine reaches it.
func (d Deploy) buildStore() string {
	if d.Store != "" {
		return d.Store
	}

	return "ssh-ng://" + d.BuildOn
}

func (h Host) targetStore() string {
	store := "ssh-ng://" + h.Deploy.Target
	if h.Darwin {
		// A shell that ssh starts on macOS has no nix in its PATH.
		store += "?remote-program=/run/current-system/sw/bin/nix-daemon"
	}

	return store
}

func (h Host) systemAttr() string {
	if h.Darwin {
		return "darwinConfigurations." + h.Name + ".system"
	}

	return "nixosConfigurations." + h.Name + ".config.system.build.toplevel"
}

// flakeSource is this repository as a flake in the store.
type flakeSource struct {
	Path  string `json:"path"`
	Locks struct {
		Nodes map[string]struct {
			Locked struct {
				Type string `json:"type"`
				URL  string `json:"url"`
			} `json:"locked"`
		} `json:"nodes"`
	} `json:"locks"`
}

func (r *Repo) flakeSource() (flakeSource, error) {
	var flake flakeSource
	// metadata names the store path, but only prefetch puts the flake there.
	if _, err := r.run("nix", "flake", "prefetch", "."); err != nil {
		return flake, err
	}
	metadata, err := r.run("nix", "flake", "metadata", "--json", ".")
	if err != nil {
		return flake, err
	}

	return flake, json.Unmarshal(metadata, &flake)
}

// hasLocalInputs says whether an input only exists on this machine, so
// that another machine cannot fetch it.
func (f flakeSource) hasLocalInputs() bool {
	for _, node := range f.Locks.Nodes {
		if node.Locked.Type == "path" || strings.HasPrefix(node.Locked.URL, "file://") {
			return true
		}
	}

	return false
}

func nix(args ...string) []string {
	return append([]string{"nix"}, args...)
}

func nixBuild(args ...string) []string {
	return append(nix("build", "--no-link", "--print-out-paths"), args...)
}

func nixCopy(to, path string) []string {
	return nix("copy", "--no-check-sigs", "--to", to, path)
}

// Which program evaluates a system, on this machine or on the one that
// builds it from the flake.
const (
	evaluatorIets = "iets"
	evaluatorNix  = "nix"
)

var evaluators = []string{evaluatorNix, evaluatorIets}

// builder is what the builds of an update have in common.
type builder struct {
	// evaluator is the one of the command line, which goes before the
	// one of a host.
	evaluator string
	// flake is only set when a build machine evaluates.
	flake flakeSource
	// certificates is the directory with the client certificate for
	// grpc stores.
	certificates string
}

// grpcCertificates is where nix-grpc-cert puts the client certificate.
func grpcCertificates() string {
	data := os.Getenv("XDG_DATA_HOME")
	if data == "" {
		data = filepath.Join(os.Getenv("HOME"), ".local", "share")
	}

	return filepath.Join(data, "nix-grpc-store")
}

// ietsStore names a store for iets. The grpc plugin of nix finds the
// client certificate itself, iets wants to be told.
func (b builder) ietsStore(store string) string {
	if !strings.HasPrefix(store, "grpc://") || strings.Contains(store, "client-cert=") {
		return store
	}
	separator := "?"
	if strings.Contains(store, "?") {
		separator = "&"
	}

	return store + separator + "client-cert=" + filepath.Join(b.certificates, "client.crt") +
		"&client-key=" + filepath.Join(b.certificates, "client.key")
}

// evaluateAndBuild is the command that evaluates a system where it runs
// and builds it in the store, the one of that machine if store is empty.
func (b builder) evaluateAndBuild(evaluator, store, installable string) []string {
	if b.evaluator != "" {
		evaluator = b.evaluator
	}
	if evaluator == evaluatorIets {
		if store == "" {
			store = "daemon"
		}

		return []string{"iets", "build", "--builder", b.ietsStore(store), installable}
	}
	if store == "" {
		return nixBuild(installable)
	}

	return nixBuild("--store", store, "--eval-store", "auto", installable)
}

// deployStep is one command of an update, and what the board shows while it
// runs.
type deployStep struct {
	phase string
	argv  []string
}

// steps build the system of a host. The last one prints its store path,
// which is then in the store of the machine that built it.
func (b builder) steps(host Host) []deployStep {
	deploy := host.Deploy
	here := ".#" + host.systemAttr()
	if deploy.BuildOn == "" {
		return []deployStep{{"building", b.evaluateAndBuild(deploy.Evaluator, "", here)}}
	}
	store := deploy.buildStore()
	building := "building on " + deploy.BuildOn
	if !deploy.evaluatesRemotely() {
		return []deployStep{{building, b.evaluateAndBuild(deploy.Evaluator, store, here)}}
	}
	upload := nixCopy(store, b.flake.Path)
	if deploy.Send == sendArchive || b.flake.hasLocalInputs() {
		upload = nix("flake", "archive", "--to", store, ".")
	}
	there := b.flake.Path + "#" + host.systemAttr()

	return []deployStep{
		{"sending the flake to " + deploy.BuildOn, upload},
		{building, ssh(deploy.BuildOn, b.evaluateAndBuild(deploy.Evaluator, "", there)...)},
	}
}

// activateSteps bring a built system to its host and activate it there.
// The machine that built it sends it, so that a system that was built
// elsewhere does not pass through this machine.
func activateSteps(host Host, action, system string) []deployStep {
	deploy := host.Deploy
	send := nixCopy(host.targetStore(), system)
	copying := "copying to " + deploy.Target
	var steps []deployStep
	switch deploy.BuildOn {
	case "":
		steps = append(steps, deployStep{copying, send})
	case deploy.Target:
	default:
		var options []string
		if deploy.ForwardAgent {
			options = forwardAgent
		}
		steps = append(steps, deployStep{copying, sshWith(options, deploy.BuildOn, send...)})
	}

	return append(steps, deployStep{"activating", ssh(deploy.Target, activation(host, action, system)...)})
}

// rebootCheck prints a line on the host if it booted another kernel,
// initrd or set of modules than the ones of the system.
func rebootCheck(host Host, system string) []string {
	return ssh(host.Deploy.Target, `for part in kernel initrd kernel-modules; do `+
		`[ "$(readlink -f /run/booted-system/$part)" = "$(readlink -f `+system+`/$part)" ] || { echo reboot; break; }; `+
		`done`)
}

func activation(host Host, action, system string) []string {
	if host.Darwin {
		// What `darwin-rebuild switch` does, which cannot activate a
		// system that it did not build.
		return []string{system + "/sw/bin/nix-env -p /nix/var/nix/profiles/system --set " + system + " && " + system + "/activate"}
	}
	// The nixos-rebuild of the new system, because the one of the
	// running system may be too old to know --store-path.
	return []string{system + "/sw/bin/nixos-rebuild", action, "--store-path", system}
}
