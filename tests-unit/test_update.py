"""Tests for the update CLI (apt output parsing)."""

import subprocess
from unittest.mock import patch

from helpers import get_bin_path, import_script

update = import_script(get_bin_path("update"))


class TestParseAptUpgradable:
    def test_counts_upgraded_and_new(self):
        text = ("Reading package lists...\n"
                "3 upgraded, 1 newly installed, 0 to remove and "
                "0 not upgraded.\n")
        assert update.parse_apt_upgradable(text) == 4

    def test_zero_pending(self):
        text = "0 upgraded, 0 newly installed, 0 to remove and 0 not upgraded.\n"
        assert update.parse_apt_upgradable(text) == 0

    def test_unparseable_is_none(self):
        assert update.parse_apt_upgradable("garbage") is None



def _done(stdout="", returncode=0):
    return subprocess.CompletedProcess([], returncode, stdout, "")


class TestProbeStates:
    """Probes tell 'not installed' apart from 'check failed'."""

    def test_missing_tools_are_not_installed(self):
        with patch.object(update, "which", return_value=None):
            assert update.rustup_updates() == update.NOT_INSTALLED
            assert update.pipx_updates() == update.NOT_INSTALLED
            assert update.flatpak_updates() == update.NOT_INSTALLED
            assert update.firmware_updates() == update.NOT_INSTALLED

    def test_failing_check_is_check_failed(self):
        with patch.object(update, "which", return_value="/usr/bin/x"), \
             patch.object(update, "run", return_value=_done("", 1)):
            assert update.rustup_updates() == update.CHECK_FAILED
            assert update.flatpak_updates() == update.CHECK_FAILED

    def _archbox_state(self, listing, which="/usr/bin/distrobox"):
        update.archbox_state.cache_clear()
        with patch.object(update, "which", return_value=which), \
             patch.object(update, "run", return_value=_done(listing)):
            return update.archbox_state()

    def test_archbox_present(self):
        listing = ("ID  | NAME     | STATUS | IMAGE\n"
                   "3d0 | archbox  | Up     | archlinux:latest\n")
        assert self._archbox_state(listing) is None

    def test_no_archbox_container(self):
        listing = ("ID  | NAME     | STATUS | IMAGE\n"
                   "3d0 | otherbox | Up     | debian:latest\n")
        assert self._archbox_state(listing) == update.NO_ARCHBOX

    def test_no_distrobox(self):
        assert self._archbox_state("", which=None) == update.NOT_INSTALLED


class TestCountLine:
    def test_states(self, capsys):
        update._count_line("rustup", update.NOT_INSTALLED)
        update._count_line("pipx", update.CHECK_FAILED)
        update._count_line("apt", 3)
        out = capsys.readouterr().out
        assert "not installed" in out and "○" in out
        assert "check failed" in out and "!" in out
        assert "3" in out and "updates pending" in out

    def test_status_strings_are_not_pending(self, capsys, monkeypatch):
        for name in ("apt_upgradable", "flatpak_updates", "pipx_updates",
                     "rustup_updates", "firmware_updates",
                     "archbox_pacman_updates", "archbox_aur_updates"):
            monkeypatch.setattr(update, name, lambda: update.CHECK_FAILED)
        monkeypatch.setattr(update, "apt_lists_age_hours", lambda: 1)
        update.cmd_status()
        assert "to update:" not in capsys.readouterr().out
