"""Batch installs with one-at-a-time fallback, per-package progress lines,
and the end-of-run problem summary."""

import io
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest.mock import MagicMock, patch

sys.path.append(str(Path(__file__).parent.parent))
sys.path.insert(0, str(Path(__file__).parent.parent / "scripts"))

import deploy
import deploy_lib
import install_arch_packages as iap


def shown(tui):
    """Messages passed to tui.show_message."""
    return [c.args[2].strip() for c in tui.show_message.call_args_list]


class TestRunStreaming(unittest.TestCase):
    def test_lines_arrive_in_order(self):
        lines = []
        deploy_lib.run_streaming(["sh", "-c", "echo a; echo b >&2; echo c"],
                                 lines.append, timeout=10)
        self.assertEqual(lines, ["a\n", "b\n", "c\n"])

    def test_failure_raises_with_output(self):
        with self.assertRaises(subprocess.CalledProcessError) as cm:
            deploy_lib.run_streaming(["sh", "-c", "echo boom; exit 3"],
                                     lambda _: None, timeout=10)
        self.assertEqual(cm.exception.returncode, 3)
        self.assertIn("boom", cm.exception.output)

    def test_timeout_kills(self):
        with self.assertRaises(subprocess.TimeoutExpired):
            deploy_lib.run_streaming(["sleep", "30"], lambda _: None, timeout=0.5)


class TestAptStdin(unittest.TestCase):
    @patch("subprocess.run", return_value=MagicMock(returncode=0))
    def test_apt_get_never_gets_the_terminal(self, mock_run):
        deploy_lib.apt_get(["install", "-y", "x"])
        cmd = mock_run.call_args.args[0]
        self.assertEqual(mock_run.call_args.kwargs["stdin"], subprocess.DEVNULL)
        self.assertIn("Dpkg::Use-Pty=0", cmd)
        self.assertEqual(cmd[:2], ["apt-get", "install"])

    @patch("subprocess.run", return_value=MagicMock(returncode=0))
    def test_no_pty_option_for_commands_that_unpack_nothing(self, mock_run):
        deploy_lib.apt_get(["update"])
        self.assertEqual(mock_run.call_args.args[0], ["apt-get", "update"])


class TestAptBatch(unittest.TestCase):
    def setUp(self):
        self.tui = MagicMock()
        for name, kwargs in {
            "apt_get": {},
            "log_error": {},
            "is_package_installed": {},
        }.items():
            p = patch.object(deploy_lib, name, **kwargs)
            setattr(self, name, p.start())
        p = patch("subprocess.run", return_value=MagicMock(returncode=0))
        self.run = p.start()
        self.addCleanup(patch.stopall)
        self.installed = {"old"}
        self.is_package_installed.side_effect = lambda p: p in self.installed

    def test_batch_success_shows_each_listed_package_once(self):
        def fake_stream(cmd, on_line, timeout, env=None, stdin=None):
            self.assertNotIn("old", cmd)
            # apt must not get the terminal: it puts it into raw mode while
            # dpkg runs, which staircases this script's progress lines.
            self.assertEqual(stdin, subprocess.DEVNULL)
            self.assertIn("Dpkg::Use-Pty=0", cmd)
            for line in ("Setting up libdep:amd64 (1) ...\n",
                         "Setting up b (2) ...\n",
                         "Setting up a (1) ...\n"):
                on_line(line)

        with patch.object(deploy_lib, "run_streaming", side_effect=fake_stream):
            ok, failed, _ = deploy_lib.install_packages(["old", "a", "b"], self.tui, 0)

        self.assertTrue(ok)
        installs = shown(self.tui)
        self.assertEqual(installs, [
            "Installing Package 1/3: old",
            "Installing Package 2/3: b",
            "Installing Package 3/3: a",
        ])
        per_package = [c for c in self.apt_get.call_args_list
                       if c.args[0][:1] == ["install"]]
        self.assertEqual(per_package, [])

    def test_unprinted_names_are_shown_after_batch(self):
        with patch.object(deploy_lib, "run_streaming"):
            deploy_lib.install_packages(["virtual-pkg"], self.tui, 0)
        self.assertEqual(shown(self.tui), ["Installing Package 1/1: virtual-pkg"])

    def test_batch_failure_falls_back_per_package(self):
        def fail(cmd, on_line, timeout, env=None, stdin=None):
            on_line("Setting up a (1) ...\n")  # finished before the failure
            self.installed.add("a")
            raise subprocess.CalledProcessError(100, cmd)

        def per_package(args, check=True, timeout=0, quiet=True):
            if args == ["install", "-y", "bad"]:
                raise subprocess.CalledProcessError(100, args)
            if args[0] == "install":
                self.installed.add(args[-1])
            return MagicMock(returncode=0)

        self.apt_get.side_effect = per_package
        with patch.object(deploy_lib, "run_streaming", side_effect=fail):
            ok, failed, _ = deploy_lib.install_packages(["a", "bad", "c"], self.tui, 0)

        self.assertFalse(ok)
        self.assertEqual(failed, ["bad"])
        self.assertEqual(shown(self.tui), [
            "Installing Package 1/3: a",
            "Installing Package 2/3: bad",
            "Installing Package 3/3: c",
        ])
        tried = [c.args[0] for c in self.apt_get.call_args_list
                 if c.args[0][:1] == ["install"]]
        self.assertEqual(tried, [["install", "-y", "bad"], ["install", "-y", "c"]])
        dpkg = [c for c in self.run.call_args_list
                if c.args[0] == ["dpkg", "--configure", "-a"]]
        self.assertEqual(len(dpkg), 1)


class TestArchboxProgress(unittest.TestCase):
    def test_marks_match(self):
        self.assertEqual(deploy_lib.PROGRESS_MARK, iap.PROGRESS_MARK)

    def test_run_logged_logs_everything_and_shows_marked_lines(self):
        script = ("echo noise; echo '[[progress]] Installing pacman Package 1/2: a'; "
                  "echo more noise; echo '[[progress]] Installing pacman Package 2/2: b'")
        progress = []
        with tempfile.TemporaryDirectory() as d, \
                patch.object(deploy_lib, "ARCHBOX_LOG_FILE", f"{d}/a.log"), \
                patch.object(deploy_lib, "user_session_command", side_effect=lambda u, c: c), \
                patch.object(deploy_lib, "get_user_home", return_value=d):
            deploy_lib._run_logged("u", ["sh", "-c", script], 10, on_progress=progress.append)
            log = Path(f"{d}/a.log").read_text()

        self.assertEqual(progress, ["Installing pacman Package 1/2: a",
                                    "Installing pacman Package 2/2: b"])
        self.assertIn("noise", log)
        self.assertIn("more noise", log)


class TestPacmanBatch(unittest.TestCase):
    def setUp(self):
        self.installed = {"old"}
        patches = [
            patch.object(iap, "is_installed", side_effect=lambda p: p in self.installed),
        ]
        for p in patches:
            p.start()
        self.addCleanup(patch.stopall)

    def progress_lines(self, out):
        return [l[len(iap.PROGRESS_MARK):] for l in out.splitlines()
                if l.startswith(iap.PROGRESS_MARK)]

    def test_batch_success(self):
        def batch(pkgs, on_installed):
            self.assertEqual(pkgs, ["a", "b"])
            for p in ("b", "a"):
                self.installed.add(p)
                on_installed(p)
            return 0

        buf = io.StringIO()
        with patch.object(iap, "run_pacman_batch", side_effect=batch), \
                patch("subprocess.run") as run, redirect_stdout(buf):
            failed = iap.install_pacman_packages(["old", "a", "b"])

        self.assertEqual(failed, [])
        run.assert_not_called()
        self.assertEqual(self.progress_lines(buf.getvalue()), [
            "Installing pacman Package 1/3: old",
            "Installing pacman Package 2/3: b",
            "Installing pacman Package 3/3: a",
        ])

    def test_batch_failure_falls_back(self):
        def single(cmd):
            pkg = cmd[-1]
            if pkg != "gone":
                self.installed.add(pkg)
                return MagicMock(returncode=0)
            return MagicMock(returncode=1)

        buf = io.StringIO()
        with patch.object(iap, "run_pacman_batch", return_value=1), \
                patch("subprocess.run", side_effect=single) as run, redirect_stdout(buf):
            failed = iap.install_pacman_packages(["a", "gone", "c"])

        self.assertEqual(failed, ["gone"])
        self.assertEqual([c.args[0][-1] for c in run.call_args_list], ["a", "gone", "c"])
        self.assertEqual(len(self.progress_lines(buf.getvalue())), 3)

    def test_pacman_op_regex(self):
        self.assertEqual(iap.PACMAN_OP.match("installing ripgrep...").group(1), "ripgrep")
        self.assertEqual(iap.PACMAN_OP.match("upgrading mesa...").group(1), "mesa")
        self.assertIsNone(iap.PACMAN_OP.match(":: installing stuff"))


class TestProblemSummary(unittest.TestCase):
    def test_lists_errors_and_warnings(self):
        buf = io.StringIO()
        with redirect_stdout(buf):
            deploy.print_problem_summary({"errors": ["e1", "e2"], "warnings": ["w1"]})
        out = buf.getvalue()
        for text in ("Errors:", "- e1", "- e2", "Warnings:", "- w1"):
            self.assertIn(text, out)

    def test_silent_when_clean(self):
        buf = io.StringIO()
        with redirect_stdout(buf):
            deploy.print_problem_summary({"errors": [], "warnings": []})
        self.assertEqual(buf.getvalue(), "")


if __name__ == "__main__":
    unittest.main()
