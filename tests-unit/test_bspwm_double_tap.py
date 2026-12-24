"""Tests for bspwm-double-tap, with a fake bspc that logs its calls."""

import os
import subprocess
import time
from pathlib import Path

import pytest

SCRIPT = (Path(__file__).resolve().parent.parent / "dotfiles-overlay"
          / "home/new-user/.local/scripts/bspwm-double-tap")


@pytest.fixture
def tap(tmp_path):
    """Return a function that taps once and returns the workspaces gone to."""
    bspc = tmp_path / "bspc"
    bspc.write_text(f"""#!/bin/bash
cur=$(cat {tmp_path}/current)
case "$*" in
    "query -D -d focused") echo "id$cur" ;;
    "query -D -d ^1") echo id1 ;;
    "desktop -f ^"*) echo "${{3#^}}" | tee {tmp_path}/current >> {tmp_path}/log ;;
esac
""")
    bspc.chmod(0o755)
    (tmp_path / "current").write_text("1")
    (tmp_path / "log").touch()
    env = {**os.environ, "PATH": f"{tmp_path}:{os.environ['PATH']}",
           "XDG_RUNTIME_DIR": str(tmp_path)}

    def run():
        subprocess.run([str(SCRIPT)], env=env, check=True, timeout=10)
        return (tmp_path / "log").read_text().split()
    run.current = tmp_path / "current"
    return run


def test_two_quick_taps_toggle_and_a_third_starts_over(tap):
    assert tap() == []
    assert tap() == ["2"]
    assert tap() == ["2"]
    assert tap() == ["2", "1"]


def test_two_slow_taps_do_nothing(tap):
    tap()
    time.sleep(0.5)
    assert tap() == []


def test_from_another_workspace_it_goes_to_1(tap):
    tap.current.write_text("3")
    tap()
    assert tap() == ["1"]
