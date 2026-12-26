"""Tests for the optional archbox step (deploy.py --with-archbox).

Everything that would touch the system (subprocess, loginctl, chown, pwd)
is mocked.
"""

import io
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import MagicMock, patch

sys.path.append(str(Path(__file__).parent.parent))

import deploy
import deploy_lib

REPO = Path(__file__).parent.parent
FAKE_PW = SimpleNamespace(pw_uid=1000, pw_gid=1000, pw_dir="/home/u")


class TestSubids(unittest.TestCase):
    def _file(self, text):
        f = tempfile.NamedTemporaryFile("w", delete=False)
        f.write(text)
        f.close()
        self.addCleanup(Path(f.name).unlink)
        return f.name

    def test_next_free_after_existing_ranges(self):
        path = self._file("a:100000:65536\nb:165536:65536\n")
        self.assertEqual(deploy_lib._next_free_subid(path), 231072)

    def test_next_free_missing_file(self):
        self.assertEqual(deploy_lib._next_free_subid("/nonexistent/subuid"), 100000)

    @patch("subprocess.run")
    def test_existing_ranges_are_left_alone(self, mock_run):
        uid = self._file("u:100000:65536\n")
        gid = self._file("u:100000:65536\n")
        self.assertFalse(deploy_lib.ensure_subids("u", uid, gid))
        mock_run.assert_not_called()

    @patch("subprocess.run")
    def test_missing_ranges_are_added(self, mock_run):
        uid = self._file("other:100000:65536\n")
        gid = self._file("")
        self.assertTrue(deploy_lib.ensure_subids("u", uid, gid))
        mock_run.assert_called_once_with(
            ["usermod", "--add-subuids", "165536-231071",
             "--add-subgids", "100000-165535", "u"],
            check=True, capture_output=True,
        )

    def test_prefix_username_is_not_a_match(self):
        path = self._file("user2:100000:65536\n")
        self.assertFalse(deploy_lib._has_subid(path, "user"))


class TestStaging(unittest.TestCase):
    def test_archbox_files_exist_in_repo(self):
        for rel in deploy_lib.ARCHBOX_FILES:
            self.assertTrue((REPO / rel).is_file(), rel)

    @patch("os.chown")
    @patch("pwd.getpwnam", return_value=FAKE_PW)
    def test_stage_copies_and_chowns(self, _pw, mock_chown):
        stage = deploy_lib.stage_archbox_files(REPO, "u")
        self.addCleanup(lambda: __import__("shutil").rmtree(stage))
        for rel in deploy_lib.ARCHBOX_FILES:
            self.assertTrue((stage / rel).is_file(), rel)
        chowned = {c.args[0] for c in mock_chown.call_args_list}
        self.assertIn(stage, chowned)
        self.assertIn(stage / "scripts/create-archbox.sh", chowned)


class TestUserSessionCommand(unittest.TestCase):
    @patch("pwd.getpwnam", return_value=FAKE_PW)
    def test_runs_as_user_with_session_env(self, _pw):
        cmd = deploy_lib.user_session_command("u", ["podman", "ps"])
        self.assertEqual(cmd[:4], ["runuser", "-u", "u", "--"])
        self.assertIn("XDG_RUNTIME_DIR=/run/user/1000", cmd)
        self.assertIn("DBUS_SESSION_BUS_ADDRESS=unix:path=/run/user/1000/bus", cmd)
        self.assertIn("HOME=/home/u", cmd)
        self.assertEqual(cmd[-2:], ["podman", "ps"])
        self.assertNotIn("-l", cmd[:4])


class TestSetupArchbox(unittest.TestCase):
    def setUp(self):
        self.tui = MagicMock()
        self.stage = Path(tempfile.mkdtemp())
        patches = {
            "which": patch("shutil.which", return_value="/usr/bin/x"),
            "lingering": patch.object(deploy_lib, "is_lingering", return_value=False),
            "enable": patch.object(deploy_lib, "enable_linger"),
            "disable": patch.object(deploy_lib, "disable_linger"),
            "subids": patch.object(deploy_lib, "ensure_subids", return_value=False),
            "stage": patch.object(deploy_lib, "stage_archbox_files", return_value=self.stage),
            "run": patch.object(deploy_lib, "_run_logged"),
            "log": patch.object(deploy_lib, "log_error"),
            "give": patch.object(deploy_lib, "give_log_to_user"),
        }
        self.m = {k: p.start() for k, p in patches.items()}
        self.addCleanup(patch.stopall)

    def test_success_runs_four_steps_and_cleans_up(self):
        ok, err, row = deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.assertTrue(ok)
        self.assertIsNone(err)
        self.assertEqual(row, 9)
        cmds = [c.args[1] for c in self.m["run"].call_args_list]
        self.assertEqual(len(cmds), 4)
        self.assertTrue(cmds[0][-1].endswith("scripts/create-archbox.sh"))
        self.assertEqual(cmds[1][:4], ["distrobox", "enter", "--no-tty", "archbox"])
        self.assertTrue(cmds[1][-1].endswith("install_arch_packages.py"))
        self.assertTrue(cmds[2][-1].endswith("setup-steam.sh"))
        # The GitHub Rust books build with archbox's mdbook, from the host,
        # before lingering is turned back off.
        self.assertEqual(cmds[3], ["rustbooks", "install", "github"])
        self.m["disable"].assert_called_once_with("u")
        self.assertFalse(self.stage.exists())

    def test_log_handed_to_user_after_last_write(self):
        order = []
        self.m["run"].side_effect = lambda *a, **k: order.append("run")
        self.m["give"].side_effect = lambda *a, **k: order.append("give")
        deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.assertEqual(order, ["run", "run", "run", "run", "give"])

    def test_log_handed_to_user_on_failure_too(self):
        self.m["enable"].side_effect = RuntimeError("no bus")
        deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.m["give"].assert_called_once_with("u")

    def test_existing_linger_is_kept(self):
        self.m["lingering"].return_value = True
        deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.m["disable"].assert_not_called()

    def test_create_failure_skips_remaining_steps(self):
        self.m["run"].side_effect = subprocess.CalledProcessError(1, "x")
        ok, err, _ = deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.assertFalse(ok)
        self.assertIn("Creating archbox container", err)
        self.assertEqual(self.m["run"].call_count, 1)
        self.m["disable"].assert_called_once_with("u")

    def test_package_failure_still_tries_steam(self):
        self.m["run"].side_effect = [
            None, subprocess.CalledProcessError(1, "x"), None, None]
        ok, err, _ = deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.assertFalse(ok)
        self.assertIn("Installing Arch packages", err)
        self.assertNotIn("Steam", err)
        self.assertEqual(self.m["run"].call_count, 4)

    def test_rust_books_failure_is_reported(self):
        self.m["run"].side_effect = [
            None, None, None, subprocess.CalledProcessError(1, "x")]
        ok, err, _ = deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.assertFalse(ok)
        self.assertIn("Installing Rust books from GitHub", err)

    def test_new_subids_trigger_podman_migrate(self):
        self.m["subids"].return_value = True
        deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        first = self.m["run"].call_args_list[0].args[1]
        self.assertEqual(first, ["podman", "system", "migrate"])

    def test_missing_distrobox_fails_without_side_effects(self):
        self.m["which"].side_effect = lambda t: None if t == "distrobox" else "/x"
        ok, err, row = deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.assertFalse(ok)
        self.assertIn("distrobox", err)
        self.assertEqual(row, 5)
        self.m["enable"].assert_not_called()

    def test_session_failure_is_reported(self):
        self.m["enable"].side_effect = RuntimeError("no bus")
        ok, err, _ = deploy_lib.setup_archbox("u", REPO, self.tui, 5)
        self.assertFalse(ok)
        self.assertIn("no bus", err)
        self.m["run"].assert_not_called()
        self.m["disable"].assert_called_once_with("u")


class TestLogFile(unittest.TestCase):
    @patch("pwd.getpwnam", return_value=FAKE_PW)
    @patch("os.chown")
    def test_run_logged_never_chowns(self, mock_chown, _pw):
        with tempfile.TemporaryDirectory() as d, \
                patch.object(deploy_lib, "ARCHBOX_LOG_FILE", f"{d}/a.log"), \
                patch.object(deploy_lib, "run_streaming"):
            deploy_lib._run_logged("u", ["true"], timeout=5)
            deploy_lib._run_logged("u", ["true"], timeout=5)
        mock_chown.assert_not_called()

    @patch("pwd.getpwnam", return_value=FAKE_PW)
    @patch("os.chown")
    def test_give_log_to_user(self, mock_chown, _pw):
        deploy_lib.give_log_to_user("u")
        mock_chown.assert_called_once_with(deploy_lib.ARCHBOX_LOG_FILE, 1000, 1000)

    @patch("pwd.getpwnam", return_value=FAKE_PW)
    @patch("os.chown")
    def test_give_logs_to_user_hands_over_both_logs(self, mock_chown, _pw):
        deploy_lib.give_logs_to_user("u")
        self.assertEqual(
            [c.args for c in mock_chown.call_args_list],
            [(deploy_lib.LOG_FILE, 1000, 1000),
             (deploy_lib.ARCHBOX_LOG_FILE, 1000, 1000)])

    @patch("pwd.getpwnam", return_value=FAKE_PW)
    @patch("os.chown", side_effect=FileNotFoundError)
    def test_give_logs_to_user_tolerates_missing_logs(self, _chown, _pw):
        deploy_lib.give_logs_to_user("u")  # no error log was written


class TestCLI(unittest.TestCase):
    def test_flag_defaults_off(self):
        self.assertFalse(deploy.parse_args(["-u", "x"]).with_archbox)
        self.assertTrue(deploy.parse_args(["-u", "x", "--with-archbox"]).with_archbox)

    @patch("deploy_lib.user_exists", return_value=True)
    def test_dry_run_lists_archbox_only_with_flag(self, _exists):
        def steps(argv):
            buf = io.StringIO()
            with redirect_stdout(buf):
                deploy.dry_run_preview(deploy.parse_args(argv), REPO)
            import json
            return [s["step"] for s in json.loads(buf.getvalue())["steps"]]

        self.assertNotIn("archbox", steps(["-u", "x", "--json"]))
        self.assertIn("archbox", steps(["-u", "x", "--json", "--with-archbox"]))


if __name__ == "__main__":
    unittest.main()
