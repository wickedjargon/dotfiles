"""Tests for secrets (encrypted key backup through a private repo).

The age/git/gh parts need the network and a passphrase; these tests cover
what gets bundled and how it is restored, in a fake $HOME.
"""

import os
import stat
from pathlib import Path

import pytest

from helpers import get_bin_path, import_script

secrets = import_script(get_bin_path("secrets"))


def mode(p):
    return stat.S_IMODE(os.stat(p).st_mode)


@pytest.fixture
def home(tmp_path, monkeypatch):
    home = tmp_path / "home"
    (home / ".ssh" / "agent").mkdir(parents=True)
    (home / ".ssh" / "id_ed25519").write_text("PRIVATE")
    (home / ".ssh" / "id_ed25519.pub").write_text("PUBLIC")
    (home / ".ssh" / "known_hosts").write_text("HOSTS")
    (home / ".ssh" / "known_hosts.old").write_text("OLD")
    st = home / ".local/state/syncthing"
    st.mkdir(parents=True)
    for f in ("cert.pem", "key.pem", "config.xml", "index-v0.14.0.db"):
        (st / f).write_text(f.upper())
    (home / ".config/rclone").mkdir(parents=True)
    (home / ".config/rclone/rclone.conf").write_text("[gdrive]")
    monkeypatch.setattr(secrets, "HOME", home)
    # No gpg calls and no systemd in tests.
    monkeypatch.setattr(secrets, "which", lambda tool: None)
    monkeypatch.setattr(secrets, "syncthing_active", lambda: False)
    return home


def wipe(home):
    import shutil
    for d in (".ssh", ".local", ".config"):
        shutil.rmtree(home / d)


class TestCollect:
    def test_bundles_only_the_listed_files(self, home, tmp_path):
        stage = tmp_path / "stage"
        stage.mkdir()
        assert secrets.collect(stage) == ["ssh", "syncthing", "rclone"]
        assert sorted(p.name for p in (stage / "ssh").iterdir()) == [
            "id_ed25519", "id_ed25519.pub", "known_hosts"]
        assert sorted(p.name for p in (stage / "syncthing").iterdir()) == [
            "cert.pem", "config.xml", "key.pem"]

    def test_empty_home_bundles_nothing(self, tmp_path, monkeypatch):
        empty = tmp_path / "empty"
        empty.mkdir()
        monkeypatch.setattr(secrets, "HOME", empty)
        monkeypatch.setattr(secrets, "which", lambda tool: None)
        stage = tmp_path / "stage"
        stage.mkdir()
        assert secrets.collect(stage) == []


class TestRestore:
    def test_round_trip_on_a_fresh_home(self, home, tmp_path):
        stage = tmp_path / "stage"
        stage.mkdir()
        secrets.collect(stage)
        wipe(home)
        assert secrets.restore(stage) == ["ssh", "syncthing", "rclone"]
        assert (home / ".ssh/id_ed25519").read_text() == "PRIVATE"
        assert mode(home / ".ssh") == 0o700
        assert mode(home / ".ssh/id_ed25519") == 0o600
        assert mode(home / ".ssh/id_ed25519.pub") == 0o644
        st = home / ".local/state/syncthing"
        assert (st / "key.pem").read_text() == "KEY.PEM"
        assert mode(st) == 0o700 and mode(st / "key.pem") == 0o600
        assert mode(home / ".config/rclone/rclone.conf") == 0o600

    def test_never_overwrites_a_different_file(self, home, tmp_path):
        stage = tmp_path / "stage"
        stage.mkdir()
        secrets.collect(stage)
        (home / ".ssh/id_ed25519").write_text("NEWER KEY")
        secrets.restore(stage)
        assert (home / ".ssh/id_ed25519").read_text() == "PRIVATE"
        kept = list((home / ".ssh").glob("id_ed25519.bak-*"))
        assert len(kept) == 1 and kept[0].read_text() == "NEWER KEY"

    def test_identical_file_makes_no_backup(self, home, tmp_path):
        stage = tmp_path / "stage"
        stage.mkdir()
        secrets.collect(stage)
        secrets.restore(stage)
        assert not list(home.rglob("*.bak-*"))

    def test_syncthing_is_stopped_while_replaced(self, home, tmp_path, monkeypatch):
        stage = tmp_path / "stage"
        stage.mkdir()
        secrets.collect(stage)
        calls = []
        monkeypatch.setattr(secrets, "syncthing_active", lambda: True)
        monkeypatch.setattr(secrets, "run", lambda cmd, **kw: calls.append(cmd[-2:]))
        secrets.restore_syncthing(stage)
        assert calls == [["stop", "syncthing.service"], ["start", "syncthing.service"]]


def test_plaintext_stays_in_runtime_dir(tmp_path, monkeypatch):
    monkeypatch.setenv("XDG_RUNTIME_DIR", str(tmp_path))
    with secrets.private_tmp() as tmp:
        assert Path(tmp).parent == tmp_path


def test_clone_private_repos(tmp_path, monkeypatch):
    import subprocess
    remotes = {}
    for name in ("pass-store", "notes"):
        src = tmp_path / f"{name}-src"
        subprocess.run(["git", "init", "-q", str(src)], check=True)
        (src / "f").write_text(name)
        subprocess.run(["git", "-C", str(src), "add", "f"], check=True)
        subprocess.run(["git", "-C", str(src), "-c", "user.name=t", "-c",
                        "user.email=t@t", "commit", "-qm", "x"], check=True)
        remotes[name] = str(src)
    home = tmp_path / "home"
    (home / ".password-store").mkdir(parents=True)   # already there: untouched
    monkeypatch.setattr(secrets, "PRIVATE_REPOS", {
        remotes["pass-store"]: home / ".password-store",
        remotes["notes"]: home / "d/notes",
    })
    secrets.clone_private_repos()
    assert (home / "d/notes/f").read_text() == "notes"
    assert list((home / ".password-store").iterdir()) == []


def test_private_repos_include_pass_store_and_notes():
    dests = {str(d.relative_to(secrets.HOME)) for d in secrets.PRIVATE_REPOS.values()}
    assert dests == {".password-store", "d/notes"}
