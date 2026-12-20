"""Tests for scripts/archbox/archbox-launcher-sync (which archbox desktop
files become host app-launcher entries) and its pacman hooks."""

from pathlib import Path

import pytest

from helpers import import_script

REPO = Path(__file__).resolve().parent.parent
sync = import_script(str(REPO / "scripts/archbox/archbox-launcher-sync"))


def desktop(tmp_path, name, body):
    p = tmp_path / name
    p.write_text("[Desktop Entry]\n" + body)
    return p


@pytest.mark.parametrize("body,expected", [
    ("Type=Application\nName=Obsidian\nExec=obsidian\n", True),
    ("Type=Application\nNoDisplay=true\n", False),
    ("Type=Application\nNoDisplay=True\n", False),
    ("Type=Application\nNoDisplay=true\nMimeType=x-scheme-handler/vscode;\n", True),
    ("Type=Application\nNoDisplay=true\nMimeType=application/x-jar;\n", False),
    ("Type=Application\nHidden=true\n", False),
    ("Type=Link\nURL=https://example.com\n", False),
    ("Name=No type\n", False),
])
def test_launcher_app_filter(tmp_path, body, expected):
    assert sync.is_launcher_app(desktop(tmp_path, "a.desktop", body)) is expected


def test_only_desktop_entry_section_counts(tmp_path):
    # NoDisplay in an action section does not hide the app itself.
    p = desktop(tmp_path, "a.desktop",
                "Type=Application\n\n[Desktop Action new]\nNoDisplay=true\n")
    assert sync.is_launcher_app(p)


def test_skip_list(tmp_path):
    p = desktop(tmp_path, "cmake-gui.desktop", "Type=Application\n")
    (tmp_path / ".config/archbox").mkdir(parents=True)
    (tmp_path / ".config/archbox/launcher-skip").write_text(
        "# dev helpers\ncmake-gui.desktop  # trailing comment\n\n")
    skip = sync.read_skip(tmp_path)
    assert skip == {"cmake-gui.desktop"}
    assert not sync.is_launcher_app(p, skip)


def test_missing_skip_file_skips_nothing(tmp_path):
    assert sync.read_skip(tmp_path) == set()


def test_shipped_skip_list_parses():
    skip = sync.read_skip(REPO / "dotfiles-overlay/home/new-user")
    assert "cmake-gui.desktop" in skip and all(s.endswith(".desktop") for s in skip)


def test_hooks_match_desktop_files_and_call_the_script():
    for name, when, op in (("archbox-launcher-add.hook", "PostTransaction", "add"),
                           ("archbox-launcher-remove.hook", "PreTransaction", "remove")):
        text = (REPO / "scripts/archbox" / name).read_text()
        assert "Target = usr/share/applications/*.desktop" in text
        assert f"When = {when}" in text
        assert f"Exec = /usr/local/bin/archbox-launcher-sync {op}" in text
        assert "NeedsTargets" in text


def test_staged_for_deploy():
    import deploy_lib
    for f in ("archbox-launcher-sync", "archbox-launcher-add.hook",
              "archbox-launcher-remove.hook"):
        assert f"scripts/archbox/{f}" in deploy_lib.ARCHBOX_FILES


def test_stale_entries(tmp_path):
    apps, launcher = tmp_path / "apps", tmp_path / "launcher"
    apps.mkdir(); launcher.mkdir()
    (apps / "com.microsoft.VSCode.desktop").write_text("")
    for name in ("archbox-com.microsoft.VSCode.desktop",  # source exists
                 "archbox-code.desktop",                  # renamed upstream
                 "archbox.desktop",                       # the container itself
                 "google-chrome.desktop"):                # not exported
        (launcher / name).write_text("")
    stale = sync.stale_entries(launcher, "archbox", apps)
    assert [p.name for p in stale] == ["archbox-code.desktop"]


def test_skipped_entries_are_stale(tmp_path):
    apps, launcher = tmp_path / "apps", tmp_path / "launcher"
    apps.mkdir(); launcher.mkdir()
    (apps / "google-chrome.desktop").write_text("")
    (launcher / "archbox-google-chrome.desktop").write_text("")
    stale = sync.stale_entries(launcher, "archbox", apps,
                               skip={"google-chrome.desktop"})
    assert [p.name for p in stale] == ["archbox-google-chrome.desktop"]
