"""Tests for emsync (straight.el package manager front end).

Real git repos in a temporary straight/repos, each with a local bare
"upstream" to update from; the batch Emacs side (emsync.el) is faked.
"""

import shutil
import subprocess

import pytest

from helpers import get_bin_path, import_script

emsync = import_script(get_bin_path("emsync"))


def sh(cwd, *args):
    return subprocess.run(["git", "-C", str(cwd), *args], check=True,
                          capture_output=True, text=True).stdout.strip()


class World:
    def __init__(self, tmp_path):
        self.tmp = tmp_path
        self.emacs = tmp_path / "emacs"
        self.repos = self.emacs / "straight/repos"
        self.repos.mkdir(parents=True)
        self.upstreams = tmp_path / "upstream"
        self.upstreams.mkdir()
        self.state = {"declared": [], "recipe_repos": [], "builds": {},
                      "grammars_missing": []}
        self.emacs_calls = []

    def add_repo(self, name, package=None, deps=()):
        """A clone tracking a bare upstream, with one commit."""
        bare = self.upstreams / f"{name}.git"
        subprocess.run(["git", "init", "-q", "--bare", "-b", "main", str(bare)], check=True)
        work = self.tmp / "work" / name
        subprocess.run(["git", "clone", "-q", str(bare), str(work)], check=True,
                       capture_output=True)
        self._config(work)
        self.commit_upstream(name, "first")
        subprocess.run(["git", "clone", "-q", str(bare), str(self.repos / name)],
                       check=True, capture_output=True)
        self._config(self.repos / name)
        package = package or name
        self.state["builds"][package] = {"repo": name, "deps": list(deps)}
        return self.repos / name

    @staticmethod
    def _config(path):
        sh(path, "config", "user.email", "t@example.com")
        sh(path, "config", "user.name", "t")

    def commit_upstream(self, name, text):
        work = self.tmp / "work" / name
        (work / "file.el").write_text(text)
        sh(work, "add", "file.el")
        sh(work, "commit", "-q", "-m", text)
        sh(work, "push", "-q", "origin", "HEAD:main")
        return sh(work, "rev-parse", "HEAD")

    def head(self, name):
        return sh(self.repos / name, "rev-parse", "HEAD")

    def declare(self, *packages):
        self.state["declared"].extend(packages)


@pytest.fixture(autouse=True)
def clean_git_env(monkeypatch):
    """The pre-commit hook runs these tests with GIT_INDEX_FILE and friends
    set for the dotfiles repo; the test repos must not see them."""
    import os
    for name in [n for n in os.environ if n.startswith("GIT_")]:
        monkeypatch.delenv(name)


@pytest.fixture
def world(tmp_path, monkeypatch):
    w = World(tmp_path)
    monkeypatch.setattr(emsync, "EMACS_DIR", w.emacs)
    monkeypatch.setattr(emsync, "STATE_DIR", tmp_path / "state")
    monkeypatch.setattr(emsync, "emacs_state", lambda: w.state)

    def fake_run_emacs(command, args=(), on_event=None):
        w.emacs_calls.append((command, list(args)))
        return 0, []
    monkeypatch.setattr(emsync, "run_emacs", fake_run_emacs)
    w.add_repo("straight.el", package="straight")
    w.state["recipe_repos"].append("straight")
    return w


# ── Which repos the config uses ─────────────────────────────────────
class TestUsedRepos:
    def test_declared_packages_their_deps_and_recipe_repos(self):
        state = {
            "declared": ["magit"],
            "recipe_repos": ["melpa", "org-elpa"],   # org-elpa has no build
            "builds": {
                "magit": {"repo": "magit", "deps": ["transient", "emacs"]},
                "transient": {"repo": "transient", "deps": ["compat"]},
                "compat": {"repo": "compat", "deps": []},
                "melpa": {"repo": "melpa", "deps": []},
                "diff-hl": {"repo": "diff-hl", "deps": []},   # removed from config
            },
        }
        assert emsync.used_repos(state) == {"magit", "transient", "compat", "melpa"}

    def test_ignores_dependencies_that_are_not_names(self):
        # A future build-cache format must not crash the status.
        state = {"declared": ["magit"], "recipe_repos": [],
                 "builds": {"magit": {"repo": "magit", "deps": ["compat", {"emacs": "28.1"}]},
                            "compat": {"repo": "compat", "deps": []}}}
        assert emsync.used_repos(state) == {"magit", "compat"}

    def test_missing_packages(self, world):
        world.add_repo("corfu")
        world.declare("corfu", "vertico")
        world.state["builds"]["gone"] = {"repo": "gone", "deps": []}
        world.declare("gone")   # built once, repo deleted since
        assert emsync.missing_packages(world.state) == ["vertico", "gone"]

    def test_resolve_repos_maps_package_to_repo(self, world):
        world.add_repo("dash.el", package="dash")
        world.add_repo("magit")
        assert emsync.resolve_repos(["dash", "magit"]) == ["dash.el", "magit"]

    def test_resolve_repos_unknown_package(self, world):
        with pytest.raises(SystemExit):
            emsync.resolve_repos(["nope"])


# ── Snapshots ───────────────────────────────────────────────────────
class TestSnapshots:
    def test_lockfile_format_round_trip(self, tmp_path):
        path = tmp_path / "s.el"
        commits = {"magit": "a" * 40, "corfu": "b" * 40}
        emsync.write_snapshot(path, "before update", commits)
        text = path.read_text()
        # straight.el's lockfile: a sorted alist, then the version keyword.
        assert text.splitlines()[1:] == [
            f'(("corfu" . "{"b" * 40}")',
            f' ("magit" . "{"a" * 40}"))',
            ":epsilon",
        ]
        assert emsync.read_snapshot(path) == commits
        assert emsync.snapshot_label(path) == "before update"

    def test_same_state_replaces_the_newest(self, world):
        world.add_repo("corfu")
        emsync.take_snapshot("before install")
        emsync.take_snapshot("before update")
        assert len(emsync.snapshots()) == 1
        assert emsync.snapshot_label(emsync.snapshots()[0]) == "before update"

    def test_take_snapshot_after_a_change(self, world):
        world.add_repo("corfu")
        emsync.take_snapshot("before install")
        world.commit_upstream("corfu", "second")
        emsync.update_repo("corfu")
        emsync.take_snapshot("before update")
        assert len(emsync.snapshots()) == 2

    def test_nothing_installed_no_snapshot(self, world):
        shutil.rmtree(world.repos / "straight.el")
        assert emsync.take_snapshot("before install") is None

    def test_find_snapshot_by_prefix(self, world):
        emsync.snap_dir().mkdir(parents=True)
        for stem in ("2026-12-01T10-00-00", "2026-12-02T10-00-00", "2026-12-02T11-00-00"):
            emsync.write_snapshot(emsync.snap_dir() / f"{stem}.el", "x", {})
        assert emsync.find_snapshot("2026-12-01").stem == "2026-12-01T10-00-00"
        assert emsync.find_snapshot("2026-12-02T11-00-00").stem == "2026-12-02T11-00-00"
        assert emsync.find_snapshot("2027") is None
        with pytest.raises(SystemExit):
            emsync.find_snapshot("2026-12-02")   # ambiguous

    def test_parse_snap_args(self, world):
        emsync.snap_dir().mkdir(parents=True)
        for stem in ("2026-12-01T10-00-00", "2026-12-02T10-00-00"):
            emsync.write_snapshot(emsync.snap_dir() / f"{stem}.el", "x", {})
        path, names = emsync.parse_snap_args(["magit"])
        assert (path.stem, names) == ("2026-12-02T10-00-00", ["magit"])   # newest
        path, names = emsync.parse_snap_args(["2026-12-01", "magit"])
        assert (path.stem, names) == ("2026-12-01T10-00-00", ["magit"])
        with pytest.raises(SystemExit):
            emsync.parse_snap_args(["2025-01-01"])

    def test_same_second_snapshots_sort_newest_first(self, world):
        emsync.snap_dir().mkdir(parents=True)
        for stem in ("2026-12-02T10-00-00", "2026-12-02T10-00-00-2",
                     "2026-12-02T10-00-00-10", "2026-12-01T23-59-59"):
            emsync.write_snapshot(emsync.snap_dir() / f"{stem}.el", "x", {})
        assert [p.stem for p in emsync.snapshots()] == [
            "2026-12-02T10-00-00-10", "2026-12-02T10-00-00-2",
            "2026-12-02T10-00-00", "2026-12-01T23-59-59"]

    def test_no_snapshots(self, world):
        with pytest.raises(SystemExit):
            emsync.parse_snap_args([])


# ── Update ──────────────────────────────────────────────────────────
class TestUpdate:
    def test_fast_forwards(self, world):
        world.add_repo("corfu")
        old = world.head("corfu")
        new = world.commit_upstream("corfu", "second")
        assert emsync.update_repo("corfu") == (old, new, None)
        assert world.head("corfu") == new

    def test_up_to_date(self, world):
        world.add_repo("corfu")
        old = world.head("corfu")
        assert emsync.update_repo("corfu") == (old, old, None)

    def test_local_edits_are_left_alone(self, world):
        repo = world.add_repo("corfu")
        old = world.head("corfu")
        world.commit_upstream("corfu", "second")
        (repo / "file.el").write_text("my edit")
        assert emsync.update_repo("corfu") == (old, old, "has local edits")
        assert (repo / "file.el").read_text() == "my edit"

    def test_moved_submodule_is_not_a_local_edit(self, world):
        sub = world.add_repo("sub")
        repo = world.add_repo("gptel")
        sh(repo, "-c", "protocol.file.allow=always", "submodule", "add", "-q", str(sub), "test")
        sh(repo, "commit", "-q", "-m", "add test submodule")
        sh(repo / "test", "commit", "-q", "--allow-empty", "-m", "moved")
        assert "test" in sh(repo, "status", "--porcelain")
        assert not emsync.is_dirty("gptel")

    def test_local_commits_block_fast_forward(self, world):
        repo = world.add_repo("corfu")
        world.commit_upstream("corfu", "second")
        (repo / "mine.el").write_text("x")
        sh(repo, "add", "mine.el")
        sh(repo, "commit", "-q", "-m", "mine")
        old = world.head("corfu")
        _, new, problem = emsync.update_repo("corfu")
        assert new == old and "fast-forward" in problem

    def test_update_all_skips_straight_unless_named(self, world):
        world.add_repo("corfu")
        world.declare("corfu")
        straight_old = world.head("straight.el")
        world.commit_upstream("straight.el", "second")
        world.commit_upstream("corfu", "second")
        emsync.cmd_update([])
        assert world.head("straight.el") == straight_old
        emsync.cmd_update(["straight.el"])
        assert world.head("straight.el") != straight_old

    def test_cmd_update_named_only_and_rebuilds_them(self, world):
        world.add_repo("corfu")
        world.add_repo("dash.el", package="dash")
        world.declare("corfu", "dash")
        corfu_old, dash_old = world.head("corfu"), world.head("dash.el")
        world.commit_upstream("corfu", "second")
        world.commit_upstream("dash.el", "second")
        emsync.cmd_update(["dash"])
        assert world.head("corfu") == corfu_old
        assert world.head("dash.el") != dash_old
        assert world.emacs_calls == [("rebuild", ["dash"])]
        assert len(emsync.snapshots()) == 1


# ── Restore ─────────────────────────────────────────────────────────
class TestRestore:
    def updated_world(self, world):
        for name in ("corfu", "vertico"):
            world.add_repo(name)
            world.declare(name)
        old = {n: world.head(n) for n in ("corfu", "vertico")}
        for name in ("corfu", "vertico"):
            world.commit_upstream(name, "second")
        emsync.cmd_update([])
        world.emacs_calls.clear()
        return old

    def test_restore_one_package(self, world):
        old = self.updated_world(world)
        vertico_new = world.head("vertico")
        emsync.cmd_snap_restore(["corfu"], yes=True)
        assert world.head("corfu") == old["corfu"]
        assert world.head("vertico") == vertico_new
        assert world.emacs_calls == [("rebuild", ["corfu"])]

    def test_restore_all_then_undo(self, world):
        old = self.updated_world(world)
        new = {n: world.head(n) for n in old}
        emsync.cmd_snap_restore([], yes=True)
        assert {n: world.head(n) for n in old} == old
        # The restore saved a snapshot first, so restoring again undoes it.
        emsync.cmd_snap_restore([], yes=True)
        assert {n: world.head(n) for n in old} == new

    def test_restore_skips_local_edits(self, world):
        old = self.updated_world(world)
        (world.repos / "corfu" / "file.el").write_text("my edit")
        emsync.cmd_snap_restore([], yes=True)
        assert world.head("corfu") != old["corfu"]
        assert (world.repos / "corfu" / "file.el").read_text() == "my edit"
        assert world.head("vertico") == old["vertico"]

    def test_restore_declined(self, world, monkeypatch):
        self.updated_world(world)
        before = {n: world.head(n) for n in ("corfu", "vertico")}
        monkeypatch.setattr("builtins.input", lambda _: "n")
        emsync.cmd_snap_restore([], yes=False)
        assert {n: world.head(n) for n in before} == before

    def test_repos_gone_and_unused_are_not_changes(self, world):
        world.add_repo("corfu")
        world.add_repo("diff-hl")
        world.declare("corfu")
        snap = {"corfu": world.head("corfu"), "diff-hl": world.head("diff-hl")}
        shutil.rmtree(world.repos / "diff-hl")
        assert emsync.snapshot_changes(snap, []) == []


# ── Clean ───────────────────────────────────────────────────────────
class TestClean:
    def test_deletes_unused_repos_and_builds(self, world):
        world.add_repo("corfu")
        world.add_repo("diff-hl")
        world.declare("corfu")
        build = world.emacs / "straight/build/diff-hl"
        build.mkdir(parents=True)
        emsync.cmd_clean([], yes=True)
        assert not (world.repos / "diff-hl").exists()
        assert not build.exists()
        assert (world.repos / "corfu").exists()
        assert "diff-hl" in emsync.read_snapshot(emsync.snapshots()[0])

    def test_nothing_unused(self, world):
        world.add_repo("corfu")
        world.declare("corfu")
        emsync.cmd_clean([], yes=True)
        assert emsync.snapshots() == []


# ── CLI ─────────────────────────────────────────────────────────────
class TestMain:
    def run(self, *args):
        return subprocess.run([str(get_bin_path("emsync")), *args],
                              capture_output=True, text=True)

    def test_help(self):
        r = self.run("--help")
        assert r.returncode == 0 and "snap restore" in r.stdout

    def test_unknown_command(self):
        assert self.run("bogus").returncode == 1

    def test_extra_arguments(self):
        assert self.run("check", "x").returncode == 1
