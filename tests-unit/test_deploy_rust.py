import unittest
import sys
import subprocess
from pathlib import Path
from unittest.mock import patch, MagicMock

sys.path.append(str(Path(__file__).parent.parent))

import deploy_lib


class TestInstallRustToolchain(unittest.TestCase):
    """install_rust_toolchain runs `rustup default stable` as the user."""

    def setUp(self):
        self.tui = MagicMock()

    @patch('deploy_lib.shutil.which', return_value=None)
    @patch('subprocess.run')
    def test_skipped_without_rustup(self, mock_run, _which):
        success, error, row = deploy_lib.install_rust_toolchain("u", self.tui, 5)
        self.assertTrue(success)
        self.assertIsNone(error)
        self.assertEqual(row, 5)
        mock_run.assert_not_called()

    @patch('deploy_lib.shutil.which', return_value='/usr/bin/rustup')
    @patch('subprocess.run')
    def test_runs_as_user(self, mock_run, _which):
        success, error, row = deploy_lib.install_rust_toolchain("u", self.tui, 5)
        self.assertTrue(success)
        self.assertEqual(row, 6)
        self.assertEqual(
            mock_run.call_args[0][0],
            ["runuser", "-u", "u", "--", "rustup", "default", "stable"],
        )

    @patch('deploy_lib.shutil.which', return_value='/usr/bin/rustup')
    @patch('subprocess.run')
    def test_adds_components_after_the_toolchain(self, mock_run, _which):
        success, _, _ = deploy_lib.install_rust_toolchain(
            "u", self.tui, 5, ["rust-analyzer", "rust-src"])
        self.assertTrue(success)
        self.assertEqual(
            [c[0][0] for c in mock_run.call_args_list],
            [["runuser", "-u", "u", "--", "rustup", "default", "stable"],
             ["runuser", "-u", "u", "--", "rustup", "component", "add",
              "rust-analyzer", "rust-src"]],
        )

    @patch('deploy_lib.log_error')
    @patch('deploy_lib.shutil.which', return_value='/usr/bin/rustup')
    @patch('subprocess.run')
    def test_failure_reports_stderr(self, mock_run, _which, _log):
        mock_run.side_effect = subprocess.CalledProcessError(
            1, "rustup", stderr="error: could not download")
        success, error, row = deploy_lib.install_rust_toolchain("u", self.tui, 5)
        self.assertFalse(success)
        self.assertIn("could not download", error)
        self.assertEqual(row, 6)


class TestReadRustupComponents(unittest.TestCase):
    def test_reads_names_and_skips_comments_and_bad_lines(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            script_dir = Path(tmp)
            (script_dir / "packages").mkdir()
            (script_dir / "packages/debian-rustup-components.txt").write_text(
                "# comment\n\nrust-analyzer   # inline\nrust-src\n--toolchain=x\n")
            with patch('deploy_lib.log_error') as log:
                self.assertEqual(deploy_lib.read_rustup_components_file(script_dir),
                                 ["rust-analyzer", "rust-src"])
            log.assert_called_once()

    def test_repo_list(self):
        self.assertEqual(
            deploy_lib.read_rustup_components_file(Path(__file__).parent.parent),
            ["rust-analyzer", "rust-src"])

    def test_missing_file(self):
        self.assertEqual(deploy_lib.read_rustup_components_file(Path("/nonexistent")), [])


if __name__ == '__main__':
    unittest.main()


class TestInstallRustBooks(unittest.TestCase):
    """install_rust_books runs `rustbooks install rustup` as the user."""

    def setUp(self):
        self.tui = MagicMock()
        self.home = Path(__import__("tempfile").mkdtemp())
        self.addCleanup(__import__("shutil").rmtree, self.home)
        patcher = patch('deploy_lib.get_user_home', return_value=str(self.home))
        patcher.start()
        self.addCleanup(patcher.stop)
        pw = patch('pwd.getpwnam', return_value=MagicMock(
            pw_dir=str(self.home), pw_uid=1000))
        pw.start()
        self.addCleanup(pw.stop)

    def _add_rustbooks(self):
        (self.home / ".local/bin").mkdir(parents=True)
        (self.home / ".local/bin/rustbooks").write_text("")

    @patch('deploy_lib.shutil.which', return_value='/usr/bin/rustup')
    @patch('subprocess.run')
    def test_skipped_without_rustbooks(self, mock_run, _which):
        success, error, row = deploy_lib.install_rust_books("u", self.tui, 5)
        self.assertEqual((success, error, row), (True, None, 5))
        mock_run.assert_not_called()

    @patch('deploy_lib.shutil.which', return_value=None)
    @patch('subprocess.run')
    def test_skipped_without_rustup(self, mock_run, _which):
        self._add_rustbooks()
        success, _, row = deploy_lib.install_rust_books("u", self.tui, 5)
        self.assertTrue(success)
        self.assertEqual(row, 5)
        mock_run.assert_not_called()

    @patch('deploy_lib.shutil.which', return_value='/usr/bin/rustup')
    @patch('subprocess.run')
    def test_runs_as_user(self, mock_run, _which):
        self._add_rustbooks()
        success, _, row = deploy_lib.install_rust_books("u", self.tui, 5)
        self.assertTrue(success)
        self.assertEqual(row, 6)
        cmd = mock_run.call_args[0][0]
        self.assertEqual(cmd[:4], ["runuser", "-u", "u", "--"])
        self.assertIn(f"HOME={self.home}", cmd)
        self.assertEqual(cmd[-3:], ["rustbooks", "install", "rustup"])

    @patch('deploy_lib.log_error')
    @patch('deploy_lib.shutil.which', return_value='/usr/bin/rustup')
    @patch('subprocess.run')
    def test_failure_reports_stderr(self, mock_run, _which, _log):
        self._add_rustbooks()
        mock_run.side_effect = subprocess.CalledProcessError(
            1, "rustbooks", stderr="✗ no local Rust docs")
        success, error, row = deploy_lib.install_rust_books("u", self.tui, 5)
        self.assertFalse(success)
        self.assertIn("no local Rust docs", error)
        self.assertEqual(row, 6)
