package main

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"sort"
	"strings"
)

// Pinned returns, per host, the files that have to be equal to a secret,
// by the name of the credential.
func (r *Repo) Pinned(hosts []string) (map[string]map[string]string, error) {
	names, err := json.Marshal(hosts)
	if err != nil {
		return nil, err
	}
	// toString keeps the place of a file in the source. As a path it
	// would be copied to the store on its own.
	out, err := r.run("nix", "eval", "--json", ".#nixosConfigurations", "--apply", `configs:
		builtins.listToAttrs (map (name: {
			inherit name;
			value = builtins.mapAttrs (_: toString) (configs.${name}.config.ship.publicFiles or { });
		}) (builtins.fromJSON `+"''"+string(names)+"''"+`))`)
	if err != nil {
		return nil, err
	}
	var pinned map[string]map[string]string

	return pinned, json.Unmarshal(out, &pinned)
}

var storeSource = regexp.MustCompile(`^/nix/store/[^/]+/(.+)$`)

func repoPath(storePath string) (string, error) {
	match := storeSource.FindStringSubmatch(storePath)
	if match == nil {
		return "", fmt.Errorf("%s is not a file of this repository", storePath)
	}

	return match[1], nil
}

// pinnedSecret returns the group and the name of the secret.
func pinnedSecret(credential string) (string, string, error) {
	name, group, ok := strings.Cut(credential, "@")
	if !ok {
		return "", "", fmt.Errorf("the pinned credential %q does not name its group", credential)
	}

	return group, name, nil
}

// writePublic makes the file equal to the secret and says whether it
// differed. Like the check before a switch, it ignores whitespace at the
// end.
func writePublic(path string, secret []byte, check bool) (bool, error) {
	current, err := os.ReadFile(path)
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return false, err
	}
	secret = bytes.TrimRight(secret, " \t\r\n")
	if err == nil && bytes.Equal(bytes.TrimRight(current, " \t\r\n"), secret) {
		return false, nil
	}
	if check {
		return true, nil
	}
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		return false, err
	}
	//nolint:gosec // A public file that is committed.
	return true, os.WriteFile(path, append(secret, '\n'), 0o644)
}

// writePublicFiles brings the files of the repository that hold a public
// value in line with the bunker. With check it only says which differ.
func writePublicFiles(r *Repo, check bool) error {
	hosts, err := r.Hosts()
	if err != nil {
		return err
	}

	hostNames := make([]string, len(hosts))
	for i, host := range hosts {
		hostNames[i] = host.Name
	}

	var pinned map[string]map[string]string
	err = step("Reading which files of the repository hold a public value", func() error {
		var err error
		pinned, err = r.Pinned(hostNames)

		return err
	})
	if err != nil {
		return err
	}
	// Several hosts name the same file.
	files := map[string]string{}
	for _, byCredential := range pinned {
		for credential, storePath := range byCredential {
			path, err := repoPath(storePath)
			if err != nil {
				return err
			}
			files[path] = credential
		}
	}
	paths := make([]string, 0, len(files))
	for path := range files {
		paths = append(paths, path)
	}
	sort.Strings(paths)

	refs := make([]secretRef, len(paths))
	for i, path := range paths {
		group, name, err := pinnedSecret(files[path])
		if err != nil {
			return err
		}
		refs[i] = secretRef{group, name}
	}
	secrets := r.Secrets(refs)

	differ, absent := 0, 0
	for i, path := range paths {
		group, name, secret := refs[i].group, refs[i].name, secrets[i].value
		if secrets[i].err != nil {
			absent++
			fmt.Fprintln(out, styleFail.Render("✗ ")+path+styleDim.Render("  "+group+"/"+name+" is not in the bunker"))

			continue
		}
		changed, err := writePublic(filepath.Join(r.dir, path), secret, check)
		if err != nil {
			return err
		}
		switch {
		case !changed:
		case check:
			differ++
			fmt.Fprintln(out, styleFail.Render("✗ ")+path+styleDim.Render("  differs from "+group+"/"+name))
		default:
			differ++
			if _, err := r.run("git", "add", "--intent-to-add", path); err != nil {
				return err
			}
			fmt.Fprintln(out, styleBusy.Render("~ ")+path+styleDim.Render("  written from "+group+"/"+name))
		}
	}
	switch {
	case absent > 0:
		return silentError{fmt.Errorf("%d secrets are missing", absent)}
	case check && differ > 0:
		return silentError{fmt.Errorf("%d files differ", differ)}
	case differ > 0:
		done(count(differ, "public file") + " written, commit before you update a host")
	default:
		done(count(len(paths), "public file") + " of this repository match the bunker")
	}

	return nil
}
