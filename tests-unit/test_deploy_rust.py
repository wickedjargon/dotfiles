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


if __name__ == '__main__':
    unittest.main()
