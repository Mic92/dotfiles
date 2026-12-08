package main

import (
	"encoding/json"
	"errors"
	"fmt"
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

// buildSteps are the commands that build the system of a host. The last
// one prints its store path, which is then in the store of the machine
// that built it. The flake is only needed when that machine evaluates.
func buildSteps(host Host, flake flakeSource) [][]string {
	deploy := host.Deploy
	here := ".#" + host.systemAttr()
	if deploy.BuildOn == "" {
		return [][]string{nixBuild(here)}
	}
	store := deploy.buildStore()
	if !deploy.evaluatesRemotely() {
		return [][]string{nixBuild("--store", store, "--eval-store", "auto", here)}
	}
	upload := nixCopy(store, flake.Path)
	if deploy.Send == sendArchive || flake.hasLocalInputs() {
		upload = nix("flake", "archive", "--to", store, ".")
	}

	return [][]string{upload, ssh(deploy.BuildOn, nixBuild(flake.Path+"#"+host.systemAttr())...)}
}

// activateSteps bring a built system to its host and activate it there.
// The machine that built it sends it, so that a system that was built
// elsewhere does not pass through this machine.
func activateSteps(host Host, action, system string) [][]string {
	deploy := host.Deploy
	send := nixCopy(host.targetStore(), system)
	var steps [][]string
	switch deploy.BuildOn {
	case "":
		steps = append(steps, send)
	case deploy.Target:
	default:
		var options []string
		if deploy.ForwardAgent {
			options = forwardAgent
		}
		steps = append(steps, sshWith(options, deploy.BuildOn, send...))
	}

	return append(steps, ssh(deploy.Target, activation(host, action, system)...))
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
