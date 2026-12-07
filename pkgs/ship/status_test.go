package main

import (
	"encoding/json"
	"slices"
	"testing"
)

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
