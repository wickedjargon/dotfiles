import unittest
import os
import sys
import subprocess
from pathlib import Path
from unittest.mock import patch, MagicMock

# Add parent directory to path
sys.path.append(str(Path(__file__).parent.parent))

import deploy_lib

class TestDeploySystem(unittest.TestCase):
    """
    Test system interaction functions in deploy_lib.py.
    """

    @patch('subprocess.run')
    def test_create_user(self, mock_run):
        # Setup mock for success
        mock_run.return_value = MagicMock(returncode=0)
        
        username = "testuser"
        success, msg = deploy_lib.create_user(username)
        
        self.assertTrue(success)
        self.assertIsNone(msg)
        
        # Verify call args
        mock_run.assert_called_with(
            ['useradd', '-m', '-s', '/bin/bash', 'testuser'],
            check=True,
            capture_output=True
        )

    @patch('subprocess.run')
    def test_create_user_failure(self, mock_run):
        # Setup mock for failure
        mock_run.side_effect = subprocess.CalledProcessError(1, ['useradd'], stderr=b"User exists")
        
        success, msg = deploy_lib.create_user("testuser")
        
        self.assertFalse(success)
        self.assertEqual(msg, "User exists")

    @patch('subprocess.run')
    def test_add_user_to_sudo(self, mock_run):
        deploy_lib.add_user_to_sudo("testuser")
        
        mock_run.assert_called_with(
            ['usermod', '-aG', 'sudo', 'testuser'],
            check=True,
            capture_output=True
        )

    @patch('subprocess.run')
    def test_add_user_to_video(self, mock_run):
        deploy_lib.add_user_to_video("testuser")
        
        mock_run.assert_called_with(
            ['usermod', '-aG', 'video', 'testuser'],
            check=True,
            capture_output=True
        )

    @patch('deploy_lib.log_error')
    @patch('subprocess.run')
    def test_install_packages(self, mock_run, mock_log_error):
        # Setup TUI mock
        MagicMock()
        
        # Setup package installed check
        # We need to mock is_package_installed, but it's used inside the function.
        # It's cleaner to mock deploy_lib.is_package_installed directly.
        pass

    @patch('deploy_lib.run_streaming')
    @patch('deploy_lib.is_package_installed')
    @patch('subprocess.run')
    def test_install_packages_mixed(self, mock_run, mock_is_installed, mock_stream):
        # Test installing a mix of existing and new packages
        packages = ['already-there', 'new-pkg']
        mock_is_installed.side_effect = lambda pkg: pkg == 'already-there'

        # apt-get update/upgrade return success so install proceeds
        mock_run.return_value = MagicMock(returncode=0)

        deploy_lib.install_packages(packages, MagicMock(), 0)

        calls = mock_run.call_args_list

        # The batch apt-get install covers ONLY new-pkg (not already-there).
        mock_stream.assert_called_once()
        install_cmd = mock_stream.call_args.args[0]
        self.assertEqual(install_cmd[:2], ['apt-get', 'install'])
        self.assertIn('new-pkg', install_cmd)
        self.assertNotIn('already-there', install_cmd)

        # Non-interactive hardening: noninteractive env, conffile policy, timeout
        self.assertEqual(
            mock_stream.call_args.kwargs['env'].get('DEBIAN_FRONTEND'), 'noninteractive'
        )
        self.assertIn('Dpkg::Options::=--force-confold', install_cmd)
        self.assertGreater(mock_stream.call_args.args[2], 0)  # timeout

        # Verify apt-get update was called
        update_calls = [c for c in calls if c[0][0][:2] == ['apt-get', 'update']]
        self.assertEqual(len(update_calls), 1)

        # Pre-installed packages must be pinned as manually installed so a
        # later autoremove can't take them out; new packages need no pin.
        mark_calls = [
            c for c in calls if c[0][0][:2] == ['apt-mark', 'manual']
        ]
        self.assertEqual(len(mark_calls), 1)
        mark_cmd = mark_calls[0][0][0]
        self.assertIn('already-there', mark_cmd)
        self.assertNotIn('new-pkg', mark_cmd)

    @patch('subprocess.Popen')
    def test_set_user_password(self, mock_popen):
        # Mock Popen context manager and communicate
        process_mock = MagicMock()
        process_mock.communicate.return_value = (None, None)
        process_mock.returncode = 0
        mock_popen.return_value = process_mock
        
        success = deploy_lib.set_user_password("user", "pass")
        
        self.assertTrue(success)
        mock_popen.assert_called_with(['chpasswd'], stdin=subprocess.PIPE)
        process_mock.communicate.assert_called_with(b'user:pass')

if __name__ == '__main__':
    unittest.main()


class TestConfigureSyncthing(unittest.TestCase):
    """configure_syncthing enables the syncthing user unit like
    `systemctl --user enable`, and starts it only if the user bus exists."""

    def setUp(self):
        import tempfile
        self.tmp = Path(tempfile.mkdtemp())
        self.home = self.tmp / "home"
        self.home.mkdir()
        self.unit = self.tmp / "syncthing.service"
        self.unit.write_text("[Unit]\n")
        self.link = (self.home / ".config/systemd/user/default.target.wants"
                     / "syncthing.service")
        patches = [
            patch.object(deploy_lib, "SYNCTHING_UNIT_FILE", self.unit),
            patch.object(deploy_lib, "get_user_home", return_value=self.home),
            patch.object(deploy_lib, "chown_paths_to_user"),
            patch("os.chown"),
            patch("pwd.getpwnam", return_value=MagicMock(pw_uid=999999, pw_gid=999999)),
        ]
        for p in patches:
            p.start()
            self.addCleanup(p.stop)

    def tearDown(self):
        import shutil
        shutil.rmtree(self.tmp)

    def test_not_installed_is_noop(self):
        self.unit.unlink()
        self.assertEqual(deploy_lib.configure_syncthing("u"), (True, None))
        self.assertFalse(self.link.is_symlink())

    @patch("subprocess.run")
    def test_enables_without_session(self, mock_run):
        self.assertEqual(deploy_lib.configure_syncthing("u"), (True, None))
        self.assertTrue(self.link.is_symlink())
        self.assertEqual(Path(os.readlink(self.link)), self.unit)
        mock_run.assert_not_called()  # no /run/user/999999/bus

    @patch("subprocess.run")
    def test_idempotent_and_replaces_wrong_link(self, mock_run):
        self.link.parent.mkdir(parents=True)
        self.link.symlink_to("/nonexistent/other.service")
        deploy_lib.configure_syncthing("u")
        deploy_lib.configure_syncthing("u")
        self.assertEqual(Path(os.readlink(self.link)), self.unit)

    @patch("subprocess.run")
    def test_starts_when_user_bus_exists(self, mock_run):
        real_exists = Path.exists
        bus = Path("/run/user/999999/bus")
        with patch.object(Path, "exists",
                          lambda self: self == bus or real_exists(self)):
            self.assertEqual(deploy_lib.configure_syncthing("u"), (True, None))
        cmds = [c.args[0] for c in mock_run.call_args_list]
        self.assertEqual(cmds[-1][-3:], ["--user", "start", "syncthing.service"])
        self.assertIn("runuser", cmds[-1])


class TestConfigureGrub(unittest.TestCase):
    """configure_grub runs update-grub only when GRUB's settings are newer than grub.cfg."""

    def setUp(self):
        import tempfile
        self.tmp = Path(tempfile.mkdtemp())
        self.defaults = self.tmp / "grub"
        self.dropins = self.tmp / "grub.d"
        self.dropins.mkdir()
        self.cfg = self.tmp / "grub.cfg"
        self.defaults.write_text("")
        self.cfg.write_text("")
        os.utime(self.defaults, (100, 100))
        os.utime(self.cfg, (200, 200))
        patches = [
            patch.object(deploy_lib, "GRUB_DEFAULTS", self.defaults),
            patch.object(deploy_lib, "GRUB_DEFAULTS_DIR", self.dropins),
            patch.object(deploy_lib, "GRUB_CFG", self.cfg),
            patch("shutil.which", return_value="/usr/sbin/update-grub"),
        ]
        for p in patches:
            p.start()
            self.addCleanup(p.stop)

    def tearDown(self):
        import shutil
        shutil.rmtree(self.tmp)

    def _dropin(self, mtime):
        f = self.dropins / "console-font.cfg"
        f.write_text("")
        os.utime(f, (mtime, mtime))

    @patch("subprocess.run")
    def test_up_to_date_is_noop(self, mock_run):
        self._dropin(150)
        self.assertEqual(deploy_lib.configure_grub(), (True, None))
        mock_run.assert_not_called()

    @patch("subprocess.run")
    def test_newer_dropin_regenerates(self, mock_run):
        self._dropin(300)
        self.assertEqual(deploy_lib.configure_grub(), (True, None))
        self.assertEqual(mock_run.call_args.args[0], ["update-grub"])

    @patch("subprocess.run")
    def test_no_grub_is_noop(self, mock_run):
        self._dropin(300)
        self.cfg.unlink()
        self.assertEqual(deploy_lib.configure_grub(), (True, None))
        with patch("shutil.which", return_value=None):
            self.assertEqual(deploy_lib.configure_grub(), (True, None))
        mock_run.assert_not_called()

    @patch("subprocess.run",
           side_effect=subprocess.CalledProcessError(1, ["update-grub"]))
    @patch.object(deploy_lib, "log_error")
    def test_failure_is_reported(self, mock_log, mock_run):
        self._dropin(300)
        ok, err = deploy_lib.configure_grub()
        self.assertFalse(ok)
        self.assertIn("grub.cfg", err)


class TestStartSessionUnits(unittest.TestCase):
    """start_session_units starts PipeWire and the SSH agent only in an already running user
    session; otherwise login starts it."""

    def setUp(self):
        import tempfile
        self.tmp = Path(tempfile.mkdtemp())
        for unit in deploy_lib.SESSION_UNITS:
            (self.tmp / unit).write_text("[Unit]\n")
        patches = [
            patch.object(deploy_lib, "SYSTEMD_USER_UNIT_DIR", self.tmp),
            patch("pwd.getpwnam",
                  return_value=MagicMock(pw_uid=999999, pw_gid=999999, pw_dir="/h")),
        ]
        for p in patches:
            p.start()
            self.addCleanup(p.stop)

    def tearDown(self):
        import shutil
        shutil.rmtree(self.tmp)

    def _with_bus(self):
        real_exists = Path.exists
        bus = Path("/run/user/999999/bus")
        return patch.object(Path, "exists",
                            lambda self: self == bus or real_exists(self))

    @patch("subprocess.run")
    def test_no_session_is_noop(self, mock_run):
        self.assertEqual(deploy_lib.start_session_units("u"), (True, None))
        mock_run.assert_not_called()

    @patch("subprocess.run")
    def test_pipewire_not_installed_is_noop(self, mock_run):
        for unit in deploy_lib.SESSION_UNITS:
            (self.tmp / unit).unlink()
        with self._with_bus():
            self.assertEqual(deploy_lib.start_session_units("u"), (True, None))
        mock_run.assert_not_called()

    @patch("subprocess.run")
    def test_starts_units_in_running_session(self, mock_run):
        with self._with_bus():
            self.assertEqual(deploy_lib.start_session_units("u"), (True, None))
        cmds = [c.args[0] for c in mock_run.call_args_list]
        self.assertEqual(cmds[0][-2:], ["--user", "daemon-reload"])
        self.assertEqual(cmds[1][-(2 + len(deploy_lib.SESSION_UNITS)):],
                         ["--user", "start", *deploy_lib.SESSION_UNITS])
        self.assertIn("runuser", cmds[1])

    @patch("subprocess.run",
           side_effect=subprocess.CalledProcessError(1, ["systemctl"]))
    @patch.object(deploy_lib, "log_error")
    def test_failure_is_reported(self, _log, _run):
        with self._with_bus():
            ok, err = deploy_lib.start_session_units("u")
        self.assertFalse(ok)
        self.assertIn("audio", err)


class TestDetectTimezone(unittest.TestCase):
    """detect_timezone runs the overlay's NetworkManager hook once and
    reports the timezone in effect."""

    def setUp(self):
        import tempfile
        self.tmp = Path(tempfile.mkdtemp())
        self.hook = self.tmp / "50-auto-timezone"
        p = patch.object(deploy_lib, "AUTO_TIMEZONE_HOOK", self.hook)
        p.start()
        self.addCleanup(p.stop)

    def tearDown(self):
        import shutil
        shutil.rmtree(self.tmp)

    @patch("subprocess.run", return_value=MagicMock(stdout="America/Vancouver\n"))
    def test_runs_the_hook_as_a_connectivity_change(self, mock_run):
        self.hook.write_text("#!/bin/sh\n")
        self.assertEqual(deploy_lib.detect_timezone(), "America/Vancouver")
        cmds = [c.args[0] for c in mock_run.call_args_list]
        self.assertEqual(cmds[0], [str(self.hook), "deploy", "connectivity-change"])
        self.assertEqual(cmds[1][0], "timedatectl")

    @patch("subprocess.run", return_value=MagicMock(stdout="Etc/UTC\n"))
    def test_without_the_hook_only_reports(self, mock_run):
        self.assertEqual(deploy_lib.detect_timezone(), "Etc/UTC")
        self.assertEqual(mock_run.call_count, 1)

    @patch.object(deploy_lib, "log_error")
    @patch("subprocess.run", side_effect=subprocess.TimeoutExpired("hook", 120))
    def test_a_hung_hook_does_not_fail_the_deploy(self, _run, _log):
        self.hook.write_text("#!/bin/sh\n")
        self.assertIsNone(deploy_lib.detect_timezone())
