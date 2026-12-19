"""Tests for screenshot capture."""

from __future__ import annotations

import subprocess
from pathlib import Path
from unittest.mock import patch

import pytest

from live_text.screenshot import (
    _collect_sway_windows,
    capture_full_screen,
    get_focused_output,
    get_window_geometries,
)


def _fake_grim(cmd: list[str], **kwargs: object) -> subprocess.CompletedProcess[str]:
    """Simulate grim by touching the output file."""
    Path(cmd[-1]).touch()
    return subprocess.CompletedProcess(cmd, 0)


class TestGetFocusedOutput:
    def test_umbriel_success(self) -> None:
        with patch("live_text.screenshot.subprocess.run") as mock_run:
            mock_run.return_value = subprocess.CompletedProcess(
                [],
                0,
                stdout='[{"name": "DP-1", "focused": false},'
                ' {"name": "eDP-1", "focused": true}]\n',
            )
            assert get_focused_output() == "eDP-1"

    def test_umbriel_not_found_falls_back_to_sway(self) -> None:
        call_count = 0

        def fake_run(
            cmd: list[str], **kwargs: object
        ) -> subprocess.CompletedProcess[str]:
            nonlocal call_count
            call_count += 1
            if cmd[0] == "umbriel":
                raise FileNotFoundError("umbriel")
            return subprocess.CompletedProcess(
                cmd, 0, stdout='[{"name": "HDMI-A-1", "focused": true}]'
            )

        with patch("live_text.screenshot.subprocess.run", side_effect=fake_run):
            assert get_focused_output() == "HDMI-A-1"
            assert call_count == 2

    def test_both_fail_returns_none(self) -> None:
        with patch(
            "live_text.screenshot.subprocess.run",
            side_effect=FileNotFoundError("not found"),
        ):
            assert get_focused_output() is None

    def test_umbriel_empty_name_falls_back(self) -> None:
        """Empty output name should not be passed to grim -o."""

        def fake_run(
            cmd: list[str], **kwargs: object
        ) -> subprocess.CompletedProcess[str]:
            if cmd[0] == "umbriel":
                return subprocess.CompletedProcess(
                    cmd, 0, stdout='[{"name": "", "focused": true}]\n'
                )
            raise FileNotFoundError("swaymsg")

        with patch("live_text.screenshot.subprocess.run", side_effect=fake_run):
            assert get_focused_output() is None

    def test_umbriel_invalid_json_falls_back(self) -> None:
        def fake_run(
            cmd: list[str], **kwargs: object
        ) -> subprocess.CompletedProcess[str]:
            if cmd[0] == "umbriel":
                return subprocess.CompletedProcess(cmd, 0, stdout="not json")
            raise FileNotFoundError("swaymsg")

        with patch("live_text.screenshot.subprocess.run", side_effect=fake_run):
            assert get_focused_output() is None


class TestGetWindowGeometries:
    def test_umbriel_success(self) -> None:
        umbriel_json = (
            '[{"title":"Firefox","x":0,"y":0,"w":1920,"h":1080,"visible":true},'
            '{"title":"Terminal","x":100,"y":100,"w":800,"h":600,"visible":true}]'
        )
        with patch("live_text.screenshot.subprocess.run") as mock_run:
            mock_run.return_value = subprocess.CompletedProcess(
                [], 0, stdout=umbriel_json
            )
            result = get_window_geometries()
        assert result == ["0,0 1920x1080 Firefox", "100,100 800x600 Terminal"]

    def test_umbriel_skips_windows_on_other_workspaces(self) -> None:
        """Hidden windows report a geometry too, but there is nothing to grab."""
        umbriel_json = (
            '[{"title":"Shown","x":11,"y":49,"w":1418,"h":900,"visible":true},'
            '{"title":"Hidden","x":11,"y":49,"w":1418,"h":900,"visible":false}]'
        )
        with patch("live_text.screenshot.subprocess.run") as mock_run:
            mock_run.return_value = subprocess.CompletedProcess(
                [], 0, stdout=umbriel_json
            )
            result = get_window_geometries()
        assert result == ["11,49 1418x900 Shown"]

    def test_umbriel_not_found_falls_back_to_sway(self) -> None:
        sway_tree = {
            "type": "root",
            "nodes": [
                {
                    "type": "output",
                    "nodes": [
                        {
                            "type": "con",
                            "name": "vim",
                            "rect": {"x": 0, "y": 0, "width": 800, "height": 600},
                            "nodes": [],
                            "floating_nodes": [],
                        }
                    ],
                    "floating_nodes": [],
                }
            ],
            "floating_nodes": [],
        }

        def fake_run(
            cmd: list[str], **kwargs: object
        ) -> subprocess.CompletedProcess[str]:
            if cmd[0] == "umbriel":
                raise FileNotFoundError("umbriel")
            import json

            return subprocess.CompletedProcess(cmd, 0, stdout=json.dumps(sway_tree))

        with patch("live_text.screenshot.subprocess.run", side_effect=fake_run):
            result = get_window_geometries()
        assert result == ["0,0 800x600 vim"]

    def test_both_fail_returns_empty(self) -> None:
        with patch(
            "live_text.screenshot.subprocess.run",
            side_effect=FileNotFoundError("not found"),
        ):
            assert get_window_geometries() == []

    def test_umbriel_skips_windows_without_geometry(self) -> None:
        umbriel_json = (
            '[{"title":"Broken","x":null,"y":0,"w":100,"h":50,"visible":true}]'
        )
        with patch("live_text.screenshot.subprocess.run") as mock_run:
            mock_run.return_value = subprocess.CompletedProcess(
                [], 0, stdout=umbriel_json
            )
            result = get_window_geometries()
        assert result == []


class TestCollectSwayWindows:
    def test_nested_containers(self) -> None:
        """Windows nested in workspace containers should be found."""
        tree: dict[str, object] = {
            "type": "root",
            "name": "root",
            "nodes": [
                {
                    "type": "output",
                    "name": "eDP-1",
                    "nodes": [
                        {
                            "type": "workspace",
                            "name": "1",
                            "nodes": [
                                {
                                    "type": "con",
                                    "name": "Terminal",
                                    "rect": {
                                        "x": 0,
                                        "y": 0,
                                        "width": 960,
                                        "height": 1080,
                                    },
                                    "nodes": [],
                                    "floating_nodes": [],
                                },
                                {
                                    "type": "con",
                                    "name": "Browser",
                                    "rect": {
                                        "x": 960,
                                        "y": 0,
                                        "width": 960,
                                        "height": 1080,
                                    },
                                    "nodes": [],
                                    "floating_nodes": [],
                                },
                            ],
                            "floating_nodes": [],
                        }
                    ],
                    "floating_nodes": [],
                }
            ],
            "floating_nodes": [],
        }
        out: list[str] = []
        _collect_sway_windows(tree, out)
        assert len(out) == 2
        assert "0,0 960x1080 Terminal" in out
        assert "960,0 960x1080 Browser" in out

    def test_floating_windows(self) -> None:
        tree: dict[str, object] = {
            "type": "workspace",
            "name": "1",
            "nodes": [],
            "floating_nodes": [
                {
                    "type": "floating_con",
                    "name": "Calculator",
                    "rect": {"x": 200, "y": 200, "width": 400, "height": 300},
                    "nodes": [],
                    "floating_nodes": [],
                }
            ],
        }
        out: list[str] = []
        _collect_sway_windows(tree, out)
        assert out == ["200,200 400x300 Calculator"]

    def test_zero_size_skipped(self) -> None:
        tree: dict[str, object] = {
            "type": "con",
            "name": "hidden",
            "rect": {"x": 0, "y": 0, "width": 0, "height": 0},
            "nodes": [],
            "floating_nodes": [],
        }
        out: list[str] = []
        _collect_sway_windows(tree, out)
        assert out == []


class TestCaptureFullScreen:
    def test_returns_temp_png(self) -> None:
        with patch("live_text.screenshot.subprocess.run", side_effect=_fake_grim):
            result = capture_full_screen()
            try:
                assert result.exists()
                assert result.suffix == ".png"
            finally:
                result.unlink(missing_ok=True)

    def test_grim_failure_cleans_up_temp_file(self) -> None:
        """Regression: temp file must not leak when grim fails."""
        created_paths: list[Path] = []

        def track_and_fail(
            cmd: list[str], **kwargs: object
        ) -> subprocess.CompletedProcess[str]:
            created_paths.append(Path(cmd[-1]))
            raise subprocess.CalledProcessError(1, "grim")

        with (
            patch("live_text.screenshot.subprocess.run", side_effect=track_and_fail),
            pytest.raises(subprocess.CalledProcessError),
        ):
            capture_full_screen()

        for p in created_paths:
            assert not p.exists(), f"Temp file leaked: {p}"

    def test_output_flag(self) -> None:
        """With output= set, grim receives -o; without it, no -o."""
        with patch(
            "live_text.screenshot.subprocess.run", side_effect=_fake_grim
        ) as mock_run:
            result = capture_full_screen(output="eDP-1")
            try:
                cmd = mock_run.call_args[0][0]
                idx = cmd.index("-o")
                assert cmd[idx + 1] == "eDP-1"
            finally:
                result.unlink(missing_ok=True)

        with patch(
            "live_text.screenshot.subprocess.run", side_effect=_fake_grim
        ) as mock_run:
            result = capture_full_screen()
            try:
                assert "-o" not in mock_run.call_args[0][0]
            finally:
                result.unlink(missing_ok=True)
