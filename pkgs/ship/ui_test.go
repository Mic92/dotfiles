package main

import (
	"strings"
	"testing"
)

func TestLiveFrameMovesOverWrappedLines(t *testing.T) {
	t.Parallel()
	var l live
	if first := l.frame([]string{strings.Repeat("x", 30), "short"}, 40); strings.Contains(first, "A") {
		t.Fatalf("first frame moves the cursor up: %q", first)
	}
	// At 10 columns the terminal wraps the 30 wide line into 3 rows.
	if next := l.frame([]string{"a", "b"}, 10); !strings.HasPrefix(next, "\033[4A\r") {
		t.Fatalf("frame after narrowing = %q, want it to move up 4 rows", next)
	}
	if next := l.frame(nil, 10); next != "\033[2A\r\033[J" {
		t.Fatalf("clearing frame = %q", next)
	}
}

func TestLiveFrameTruncatesToTerminal(t *testing.T) {
	t.Parallel()
	var l live
	if got := l.frame([]string{strings.Repeat("x", 30)}, 10); !strings.HasPrefix(got, "\rxxxxxxxx…\033[K\n") {
		t.Fatalf("frame = %q", got)
	}
}
