package main

import (
	"encoding/json"
	"errors"
	"slices"
	"testing"
)

func TestUpdateGeneratesWhatApplyCanMake(t *testing.T) {
	t.Parallel()

	for _, c := range []struct {
		name     string
		before   hostStatus
		applyErr error
		applied  int
		lacking  int
	}{
		{"all there", hostStatus{}, nil, 0, 0},
		{"only by hand", hostStatus{missing: []string{"hand/token"}}, nil, 0, 1},
		{"to generate", hostStatus{generate: []string{"demo/token"}, missing: []string{"hand/token"}}, nil, 1, 1},
		{"apply fails", hostStatus{generate: []string{"demo/token"}}, errors.New("denied"), 1, 1},
	} {
		applied := 0
		current := c.before
		all, err := secretsForUpdate(
			func() ([]hostStatus, error) { return []hostStatus{current}, nil },
			func() error {
				applied++
				if c.applyErr == nil {
					current.generate = nil
				}

				return c.applyErr
			})
		if !errors.Is(err, c.applyErr) || applied != c.applied || len(all) != 1 || all[0].lacking() != c.lacking {
			t.Errorf("%s: applied %d times, left %+v", c.name, applied, all)
		}
	}
}

func TestStatusPicksWhatTheHostNeedsFromTheReport(t *testing.T) {
	t.Parallel()

	var report applyReport

	err := json.Unmarshal([]byte(`{
		"generated": ["demo/token", "other/unused"],
		"waiting": [{"secret": "worker/env", "needs": ["hand/token"]}],
		"missing": ["hand/token", "nixbot/gitea-token"],
		"failed": ["demo/derived"],
		"deleted": []
	}`), &report)
	if err != nil {
		t.Fatal(err)
	}

	needs := []string{"demo/token", "demo/derived", "worker/env", "pki/ca.crt"}
	status := statusOf("web1", needs, report)
	// The host does not load hand/token itself, but it cannot do without.
	if status.total != 4 ||
		!slices.Equal(status.generate, []string{"demo/token"}) ||
		!slices.Equal(status.waiting, []string{"worker/env"}) ||
		!slices.Equal(status.missing, []string{"hand/token"}) ||
		!slices.Equal(status.failed, []string{"demo/derived"}) {
		t.Errorf("status = %+v", status)
	}

	if statusOf("web2", []string{"pki/ca.crt"}, report).lacking() != 0 {
		t.Error("a host whose secrets are all there lacks something")
	}
}
