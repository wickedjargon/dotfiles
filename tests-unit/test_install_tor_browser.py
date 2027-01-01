"""Tests for scripts/install-debian-tor-browser.sh, with a fake curl that
serves a small tarball in place of Tor Browser."""

import os
import subprocess
import tarfile
from pathlib import Path

import pytest

SCRIPT = (Path(__file__).resolve().parent.parent
          / "scripts/install-debian-tor-browser.sh")

REGISTER = """#!/bin/bash
cat > /dev/null   # would swallow the installer, were it on stdin
[ "$1" = --register-app ] || exit 1
mkdir -p "$HOME/.local/share/applications"
echo "[Desktop Entry]" > "$HOME/.local/share/applications/start-tor-browser.desktop"
"""


@pytest.fixture
def install(tmp_path):
    """Return a function that installs a given start-tor-browser."""
    def run(start_script):
        browser = tmp_path / "src/tor-browser/Browser"
        browser.mkdir(parents=True)
        (browser / "start-tor-browser").write_text(start_script)
        (browser / "start-tor-browser").chmod(0o755)
        with tarfile.open(tmp_path / "tor.tar.xz", "w:xz") as tar:
            tar.add(browser.parent, "tor-browser")
        bin_dir = tmp_path / "bin"
        bin_dir.mkdir()
        (bin_dir / "curl").write_text(f"""#!/bin/bash
if [ "$3" = -o ]; then cp "{tmp_path}/tor.tar.xz" "$4"
else echo '<a href="15.0.1/">'; fi
""")
        (bin_dir / "uname").write_text("#!/bin/sh\necho x86_64\n")
        for f in bin_dir.iterdir():
            f.chmod(0o755)
        home = tmp_path / "home"
        home.mkdir()
        # As deploy_lib.install_tor_browser runs it: piped to bash.
        result = subprocess.run(
            ["bash", "-s"], input=SCRIPT.read_text(), text=True,
            capture_output=True, timeout=30,
            env={"HOME": str(home), "PATH": f"{bin_dir}:{os.environ['PATH']}"})
        return home, result
    return run


def test_adds_a_launcher_entry(install):
    home, result = install(REGISTER)
    assert result.returncode == 0, result.stderr
    assert (home / ".local/share/applications/start-tor-browser.desktop").exists()
    # The command is the overlay's ~/.local/scripts/tor-browser: the
    # installer leaves no other one in ~/.local/bin.
    assert not (home / ".local/bin/tor-browser").exists()
    assert "installed successfully" in result.stdout


def test_a_failed_entry_does_not_fail_the_install(install):
    _, result = install("#!/bin/sh\nexit 1\n")
    assert result.returncode == 0
    assert "Warning" in result.stderr
    assert "installed successfully" in result.stdout
