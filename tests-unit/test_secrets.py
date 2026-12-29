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
    (home / ".config/mullvad").mkdir()
    (home / ".config/mullvad/identity.conf").write_text("PrivateKey = K")
    os.chmod(home / ".config/mullvad/identity.conf", 0o644)
    for f in secrets.SIGNING_KEYS.values():
        (home / f).parent.mkdir(parents=True)
        (home / f).write_text(f)
    (home / ".config/google-calendar").mkdir()
    (home / ".config/google-calendar/credentials.json").write_text("CLIENT")
    (home / ".config/google-calendar/token.json").write_text("TOKEN")
    os.chmod(home / ".config/google-calendar/token.json", 0o644)
    for name, f in secrets.API_KEYS.items():
        (home / f).parent.mkdir(parents=True)
        (home / f).write_text(name.upper())
        os.chmod(home / f, 0o644)
    (home / ".gitconfig").write_text("[user]\n\tname = Me\n")
    monkeypatch.setattr(secrets, "HOME", home)
    # No gpg calls and no systemd in tests.
    monkeypatch.setattr(secrets, "which", lambda tool: None)
    monkeypatch.setattr(secrets, "syncthing_active", lambda: False)
    return home


def wipe(home):
    import shutil
    for d in (".ssh", ".local", ".config", "d", "tgtg-apk"):
        shutil.rmtree(home / d)
    (home / ".gitconfig").unlink()


class TestCollect:
    def test_bundles_only_the_listed_files(self, home, tmp_path):
        stage = tmp_path / "stage"
        stage.mkdir()
        assert secrets.collect(stage) == [
            "ssh", "syncthing", "rclone", "mullvad", "signing",
            "google-calendar", "api-keys", "git"]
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
        assert secrets.restore(stage) == [
            "ssh", "syncthing", "rclone", "mullvad", "signing",
            "google-calendar", "api-keys", "git"]
        assert (home / ".ssh/id_ed25519").read_text() == "PRIVATE"
        assert mode(home / ".ssh") == 0o700
        assert mode(home / ".ssh/id_ed25519") == 0o600
        assert mode(home / ".ssh/id_ed25519.pub") == 0o644
        st = home / ".local/state/syncthing"
        assert (st / "key.pem").read_text() == "KEY.PEM"
        assert mode(st) == 0o700 and mode(st / "key.pem") == 0o600
        assert mode(home / ".config/rclone/rclone.conf") == 0o600
        # The WireGuard key comes back private, whatever it was before.
        assert (home / ".config/mullvad/identity.conf").read_text() == "PrivateKey = K"
        assert mode(home / ".config/mullvad/identity.conf") == 0o600
        for f in secrets.SIGNING_KEYS.values():
            assert (home / f).read_text() == f
            assert mode(home / f) == 0o600

    def test_google_calendar_and_git_identity_come_back(self, home, tmp_path):
        stage = tmp_path / "stage"
        stage.mkdir()
        secrets.collect(stage)
        wipe(home)
        secrets.restore(stage)
        gcal = home / ".config/google-calendar"
        assert (gcal / "credentials.json").read_text() == "CLIENT"
        assert (gcal / "token.json").read_text() == "TOKEN"
        assert mode(gcal) == 0o700 and mode(gcal / "token.json") == 0o600
        assert (home / ".gitconfig").read_text() == "[user]\n\tname = Me\n"

    def test_api_keys_come_back_private(self, home, tmp_path):
        stage = tmp_path / "stage"
        stage.mkdir()
        secrets.collect(stage)
        wipe(home)
        secrets.restore(stage)
        for name, f in secrets.API_KEYS.items():
            assert (home / f).read_text() == name.upper()
            assert mode(home / f) == 0o600 and mode((home / f).parent) == 0o700

    def test_changed_api_key_changes_the_fingerprint(self, home):
        before = secrets.keys_fingerprint()
        (home / secrets.API_KEYS["u"]).write_text("NEW")
        assert secrets.keys_fingerprint() != before

    def test_refreshed_calendar_token_is_not_a_change(self, home):
        # google-calendar rewrites the token about hourly; that alone must
        # not make every push ask for the passphrase.
        before = secrets.keys_fingerprint()
        (home / ".config/google-calendar/token.json").write_text("REFRESHED")
        assert secrets.keys_fingerprint() == before
        (home / ".config/google-calendar/credentials.json").write_text("NEW")
        assert secrets.keys_fingerprint() != before

    def test_changed_signing_key_changes_the_fingerprint(self, home):
        before = secrets.keys_fingerprint()
        (home / secrets.SIGNING_KEYS["author.p12"]).write_text("NEW")
        assert secrets.keys_fingerprint() != before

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


# ── Notes and pass store ────────────────────────────────────────────
def git(cwd, *args):
    import subprocess
    return subprocess.run(["git", "-C", str(cwd), "-c", "user.name=t", "-c",
                           "user.email=t@t", *args], check=True,
                          capture_output=True, text=True).stdout.strip()


@pytest.fixture
def notes(tmp_path, monkeypatch):
    """~/d/notes cloned from a bare remote, with one commit."""
    import subprocess
    home = tmp_path / "home"
    bare = tmp_path / "notes.git"
    subprocess.run(["git", "init", "-q", "--bare", "-b", "main", str(bare)], check=True)
    seed = tmp_path / "seed"
    subprocess.run(["git", "clone", "-q", str(bare), str(seed)], check=True,
                   capture_output=True)
    (seed / "a.md").write_text("a")
    git(seed, "add", "a.md")
    git(seed, "commit", "-qm", "first")
    git(seed, "push", "-q", "origin", "HEAD:main")
    dest = home / "d/notes"
    subprocess.run(["git", "clone", "-q", str(bare), str(dest)], check=True,
                   capture_output=True)
    git(dest, "config", "user.name", "t")
    git(dest, "config", "user.email", "t@t")
    monkeypatch.setattr(secrets, "HOME", home)
    monkeypatch.setattr(secrets, "PRIVATE_REPOS", {str(bare): dest})
    return dest, bare, seed


def test_push_commits_and_pushes_changes(notes):
    dest, bare, _ = notes
    (dest / "a.md").write_text("edited")
    (dest / "new.md").write_text("new")
    assert secrets.push_private_repo(dest) == "~/d/notes pushed (1 commit)"
    assert git(bare, "show", "main:new.md") == "new"
    assert git(dest, "status", "--porcelain") == ""


def test_push_with_nothing_new(notes):
    dest, _, _ = notes
    assert secrets.push_private_repo(dest) == "~/d/notes up to date"


def test_push_rebases_on_remote_changes(notes):
    dest, bare, seed = notes
    (seed / "phone.md").write_text("from the phone")
    git(seed, "add", "phone.md")
    git(seed, "commit", "-qm", "phone")
    git(seed, "push", "-q", "origin", "HEAD:main")
    (dest / "laptop.md").write_text("from the laptop")
    assert secrets.push_private_repo(dest) == "~/d/notes pushed (1 commit)"
    assert git(bare, "show", "main:phone.md") == "from the phone"
    assert git(bare, "show", "main:laptop.md") == "from the laptop"


def test_pull_updates_existing_clone(notes):
    dest, _, seed = notes
    (seed / "b.md").write_text("b")
    git(seed, "add", "b.md")
    git(seed, "commit", "-qm", "second")
    git(seed, "push", "-q", "origin", "HEAD:main")
    secrets.clone_private_repos()
    assert (dest / "b.md").read_text() == "b"


def test_fingerprint_follows_the_keys_not_their_times(home):
    first = secrets.keys_fingerprint()
    os.utime(home / ".ssh/id_ed25519", (0, 0))
    assert secrets.keys_fingerprint() == first
    (home / ".ssh/id_ed25519").write_text("NEW KEY")
    assert secrets.keys_fingerprint() != first


def test_fingerprint_sees_gpg_key_files(home):
    keydir = home / ".gnupg/private-keys-v1.d"
    keydir.mkdir(parents=True)
    (keydir / "A.key").write_text("protected")
    first = secrets.keys_fingerprint()
    (keydir / "B.key").write_text("another")
    assert secrets.keys_fingerprint() != first


def test_fingerprint_sees_a_new_mullvad_key(home):
    first = secrets.keys_fingerprint()
    (home / ".config/mullvad/identity.conf").write_text("PrivateKey = NEW")
    assert secrets.keys_fingerprint() != first
