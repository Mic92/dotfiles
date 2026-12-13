package main

import (
	"errors"
	"testing"
)

func TestFlakeIsOursEvenWhereTheArgumentsAreNot(t *testing.T) {
	t.Parallel()

	for _, args := range [][]string{
		{"--flake", "/repo", "secrets", "get", "-q", "--group", "g"},
		{"secrets", "--flake=/repo", "get", "-q"},
		{"--flake", "/repo", "secrets", "apply", "--dry-run"},
		{"--flake", "/repo", "secrets", "status"},
	} {
		var opened string
		root := newRootCmd(func(dir string) (*Repo, error) {
			opened = dir

			return nil, errors.New("stop")
		})
		root.SetArgs(args)
		if err := root.Execute(); err == nil || err.Error() != "stop" {
			t.Errorf("%v: err = %v", args, err)
		}
		if opened != "/repo" {
			t.Errorf("%v: opened %q", args, opened)
		}
	}
}
