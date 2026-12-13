// ship installs and updates the machines of this repository.
package main

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

func main() {
	if err := rootCmd().Execute(); err != nil {
		if _, quiet := errors.AsType[silentError](err); !quiet {
			fmt.Fprintln(os.Stderr, styleFail.Render("error: ")+err.Error())
		}
		os.Exit(1)
	}
}

// silentError is returned when the failure was already shown.
type silentError struct{ error }

func rootCmd() *cobra.Command { return newRootCmd(openRepo) }

func newRootCmd(open func(dir string) (*Repo, error)) *cobra.Command {
	var flake string
	root := &cobra.Command{
		Use:           "ship",
		Short:         "Install and update the machines of this repository",
		SilenceUsage:  true,
		SilenceErrors: true,
	}
	root.PersistentFlags().StringVar(&flake, "flake", "", "the repository (default: found from the working directory)")
	repo := func() (*Repo, error) { return open(flake) }

	root.AddCommand(initCmd(repo), secretsCmd(repo), installCmd(repo), updateCmd(repo), listCmd(repo))

	return root
}

func initCmd(repo func() (*Repo, error)) *cobra.Command {
	opts := initOptions{admin: os.Getenv("USER")}
	cmd := &cobra.Command{
		Use:   "init",
		Short: "Set up the secret bunker of this repository",
		Long: `Set up the secret bunker of this repository.

It makes what is missing: the key of the admin, the recovery key for the
backups, and the bunker itself with all secrets that can be generated.
The bunker lives on this machine until the host that runs it is
installed.

The recovery key is printed once on stdout and stored nowhere.`,
		Args: cobra.NoArgs,
		RunE: func(*cobra.Command, []string) error {
			r, err := repo()
			if err != nil {
				return err
			}

			return initShip(r, opts)
		},
	}
	cmd.Flags().StringVar(&opts.admin, "admin", opts.admin, "your name in the bunker")
	cmd.Flags().StringArrayVar(&opts.recipients, "recipient", nil,
		"print the recovery key encrypted for this age recipient or ssh public key")
	cmd.Flags().BoolVar(&opts.json, "json", false, "print the ids and the recovery key as JSON")
	cmd.Flags().BoolVar(&opts.verify, "verify-recovery", false,
		"read a recovery key and check that it is the one of this repository")
	cmd.Flags().BoolVar(&opts.empty, "empty", false,
		"generate no secrets, so that existing ones can be stored first")

	return cmd
}

func statusCmd(repo func() (*Repo, error)) *cobra.Command {
	return &cobra.Command{
		Use:   "status [HOST...]",
		Short: "Show which secrets the hosts still lack",
		RunE: func(_ *cobra.Command, args []string) error {
			r, err := repo()
			if err != nil {
				return err
			}

			return r.withBunker(func() error { return status(r, args) })
		},
	}
}

// passthrough runs an app of the flake with the terminal of the user.
// ourNames writes the hints of the bunker with the commands of ship, so
// that they can be run as they are printed.
type ourNames struct{ to io.Writer }

func (w ourNames) Write(text []byte) (int, error) {
	renamed := bytes.ReplaceAll(text, []byte("secret-bunker-iroh client "), []byte("ship secrets "))
	if _, err := w.to.Write(renamed); err != nil {
		return 0, err
	}

	return len(text), nil
}

// takeFlake reads --flake where it comes before arguments that go to
// another program, since cobra leaves it to us when it parses no flags.
func takeFlake(cmd *cobra.Command, args []string) ([]string, error) {
	for len(args) > 0 {
		value, found := strings.CutPrefix(args[0], "--flake=")
		switch {
		case found:
			args = args[1:]
		case args[0] == "--flake" && len(args) > 1:
			value, args = args[1], args[2:]
		default:
			return args, nil
		}
		if err := cmd.Root().PersistentFlags().Set("flake", value); err != nil {
			return nil, err
		}
	}

	return args, nil
}

func passthrough(repo func() (*Repo, error), app string, args []string) error {
	r, err := repo()
	if err != nil {
		return err
	}

	return r.withBunker(func() error {
		program, err := r.app(app)
		if err != nil {
			return err
		}
		cmd := command(program, args...)
		cmd.Dir = r.dir
		cmd.Stdin, cmd.Stdout, cmd.Stderr = os.Stdin, ourNames{os.Stdout}, ourNames{os.Stderr}
		if err := cmd.Run(); err != nil {
			return silentError{err}
		}

		return nil
	})
}

func applyCmd(repo func() (*Repo, error)) *cobra.Command {
	return &cobra.Command{
		Use:   "apply [--write-public] [APPLY-ARGS...]",
		Short: "Bring the bunker in line with the secrets of this repository",
		Long: `Bring the bunker in line with the secrets of this repository.

Some public values are needed when the configuration is evaluated, such
as the certificate of a CA. They are files of this repository, and a host
refuses a switch when one differs from the bunker. With --write-public these
files are written after the secrets are made, and with --dry-run as well
only the ones that differ are named.

The other arguments go to secret-bunker-iroh apply.`,
		// The arguments of apply are not ours to parse.
		DisableFlagParsing: true,
		RunE: func(cmd *cobra.Command, args []string) error {
			if slices.Contains(args, "--help") || slices.Contains(args, "-h") {
				return cmd.Help()
			}
			args, err := takeFlake(cmd, args)
			if err != nil {
				return err
			}

			writePublic := slices.Contains(args, "--write-public")
			args = slices.DeleteFunc(args, func(arg string) bool { return arg == "--write-public" })

			if !writePublic {
				return passthrough(repo, appApply, args)
			}

			r, err := repo()
			if err != nil {
				return err
			}

			return r.withBunker(func() error {
				// Files are also written for the secrets that an apply
				// could make when it failed for others.
				applied := passthrough(func() (*Repo, error) { return r, nil }, appApply, args)

				return errors.Join(applied, writePublicFiles(r, slices.Contains(args, "--dry-run")))
			})
		},
	}
}

func secretsCmd(repo func() (*Repo, error)) *cobra.Command {
	cmd := &cobra.Command{
		Use:   "secrets apply|status|push|files|get|put|ls|... [ARGS...]",
		Short: "Generate, check, read and store the secrets of the bunker",
		Long: `Generate, check, read and store the secrets of the bunker.

Every command that is not listed below goes to secret-bunker-iroh
client, for example:

  ship secrets put --group nixbot --name gitea-token
  ship secrets get --group shared --name ssh-ca.public-key
  ship secrets ls --group stalwart`,
		Args:               cobra.ArbitraryArgs,
		DisableFlagParsing: true,
		RunE: func(cmd *cobra.Command, args []string) error {
			args, err := takeFlake(cmd, args)
			if err != nil {
				return err
			}
			if len(args) == 0 || args[0] == "--help" || args[0] == "-h" {
				return cmd.Help()
			}

			return passthrough(repo, appClient, args)
		},
	}
	cmd.AddCommand(applyCmd(repo), statusCmd(repo), pushCmd(repo), filesCmd(repo))

	return cmd
}

func listCmd(repo func() (*Repo, error)) *cobra.Command {
	return &cobra.Command{
		Use:   "list",
		Short: "Show the hosts",
		Args:  cobra.NoArgs,
		RunE: func(*cobra.Command, []string) error {
			r, err := repo()
			if err != nil {
				return err
			}
			hosts, err := r.Hosts()
			if err != nil {
				return err
			}
			printHosts(hosts)

			return nil
		},
	}
}

func filesCmd(repo func() (*Repo, error)) *cobra.Command {
	return &cobra.Command{
		Use:   "files HOST DIR",
		Short: "Fetch the secrets that a host keeps on disk into a directory",
		Long: `Fetch the secrets that a host keeps on disk into a directory.

The directory is laid out like the root of the host, so it can be given
to nixos-anywhere as --extra-files.`,
		Args: cobra.ExactArgs(2),
		RunE: func(_ *cobra.Command, args []string) error {
			r, err := repo()
			if err != nil {
				return err
			}

			host, err := r.Host(args[0])
			if err != nil {
				return err
			}

			return r.withBunker(func() error { return stage(r, host, args[1]) })
		},
	}
}

func pushCmd(repo func() (*Repo, error)) *cobra.Command {
	var target string
	cmd := &cobra.Command{
		Use:   "push HOST",
		Short: "Copy the secrets that a host keeps on disk to the running host",
		Args:  cobra.ExactArgs(1),
		RunE: func(_ *cobra.Command, args []string) error {
			r, err := repo()
			if err != nil {
				return err
			}

			return push(r, args[0], target)
		},
	}
	cmd.Flags().StringVar(&target, "target", "", "ssh destination (default: the target of the host)")

	return cmd
}

func installCmd(repo func() (*Repo, error)) *cobra.Command {
	var target string
	cmd := &cobra.Command{
		Use:   "install HOST [-- NIXOS-ANYWHERE-ARGS...]",
		Short: "Install a host with nixos-anywhere, with its secrets on disk",
		Long: `Install a host with nixos-anywhere, with its secrets on disk.

The machine at the target is wiped. It only has to be reachable by ssh,
for example a rescue system or the installer image.

What nixos-facter finds on the machine is written to
machines/HOST/facter.json, which the configuration of the host reads.
Commit the file afterwards.

When the bunker still lives on this machine, the host that is to run it
takes it along.`,
		Args: cobra.MinimumNArgs(1),
		RunE: func(_ *cobra.Command, args []string) error {
			r, err := repo()
			if err != nil {
				return err
			}

			return install(r, args[0], target, args[1:])
		},
	}
	cmd.Flags().StringVar(&target, "target", "", "ssh destination (default: the target of the host)")

	return cmd
}

func updateCmd(repo func() (*Repo, error)) *cobra.Command {
	var opts updateOptions
	cmd := &cobra.Command{
		Use:   "update [HOST...]",
		Short: "Build hosts and switch them to the new system",
		Long: `Build hosts and switch them to the new system.

Without a host, every host is updated that is not marked as explicit.`,
		RunE: func(_ *cobra.Command, args []string) error {
			r, err := repo()
			if err != nil {
				return err
			}

			return update(r, args, opts)
		},
	}
	cmd.Flags().StringVar(&opts.tag, "tag", "", "update the hosts with this tag")
	cmd.Flags().StringVar(&opts.action, "action", "switch", "switch, boot, test or dry-activate")
	cmd.Flags().StringVar(&opts.evaluator, "evaluator", "",
		"nix or iets, what evaluates a system instead of deploy.evaluator")
	cmd.Flags().BoolVarP(&opts.verbose, "verbose", "v", false, "show the output of the builds")

	return cmd
}
