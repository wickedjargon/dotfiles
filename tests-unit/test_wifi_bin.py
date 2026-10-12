"""Tests for the wifi CLI in .local/bin."""

import unittest
from unittest.mock import patch, MagicMock

from helpers import get_bin_path, import_script

wifi = import_script(get_bin_path("wifi"))


class TestSavedConnections(unittest.TestCase):
    @patch.object(wifi, "nmcli")
    def test_colon_in_profile_name(self, mock_nmcli):
        """Profile names with escaped colons must parse and unescape."""
        mock_nmcli.return_value = MagicMock(
            returncode=0,
            stdout=(r"Home\:5GHz:uuid-1:802-11-wireless" + "\n"
                    "Cafe:uuid-2:802-11-wireless\n"
                    "Wired:uuid-3:802-3-ethernet\n"),
        )
        conns = wifi.get_saved_connections()
        names = [c["name"] for c in conns]
        self.assertEqual(names, ["Home:5GHz", "Cafe"])

    @patch.object(wifi, "nmcli")
    def test_nmcli_failure_returns_empty(self, mock_nmcli):
        mock_nmcli.return_value = MagicMock(returncode=1, stdout="")
        self.assertEqual(wifi.get_saved_connections(), [])


class TestQrEscape(unittest.TestCase):
    def test_special_chars_escaped(self):
        self.assertEqual(wifi.qr_escape('a;b,c:d"e'), r'a\;b\,c\:d\"e')

    def test_backslash_escaped_first(self):
        self.assertEqual(wifi.qr_escape(r"a\;b"), r"a\\\;b")

    def test_plain_value_unchanged(self):
        self.assertEqual(wifi.qr_escape("MyNet123"), "MyNet123")


class TestGetSecurityProfile(unittest.TestCase):
    @patch.object(wifi, "nmcli")
    def test_parses_fields(self, mock_nmcli):
        mock_nmcli.return_value = MagicMock(
            returncode=0,
            stdout=("802-11-wireless-security.key-mgmt:wpa-psk\n"
                    "802-11-wireless-security.psk:hunter2\n"
                    "802-11-wireless-security.wep-key0:\n"
                    "802-11-wireless.hidden:yes\n"),
        )
        profile = wifi.get_security_profile("MyNet")
        self.assertEqual(profile, {"key_mgmt": "wpa-psk", "psk": "hunter2",
                                   "wep_key": "", "hidden": True})

    @patch.object(wifi, "nmcli")
    def test_unreadable_profile_is_none(self, mock_nmcli):
        mock_nmcli.return_value = MagicMock(returncode=10, stdout="")
        self.assertIsNone(wifi.get_security_profile("MyNet"))


class TestCmdShare(unittest.TestCase):
    @staticmethod
    def _profile(**kwargs):
        profile = {"key_mgmt": "", "psk": "", "wep_key": "", "hidden": False}
        profile.update(kwargs)
        return profile

    def _payload(self, conn, profile):
        """Run cmd_share with mocked deps; return the qrencode payload."""
        with patch("shutil.which", return_value="/usr/bin/qrencode"), \
             patch.object(wifi, "get_active_connection", return_value=conn), \
             patch.object(wifi, "get_security_profile",
                          return_value=profile), \
             patch.object(wifi.subprocess, "run") as mock_run:
            mock_run.return_value = MagicMock(
                returncode=0, stdout="<qr>", stderr="")
            wifi.cmd_share()
            return mock_run.call_args[0][0][-1]

    def test_wpa_payload_includes_password(self):
        payload = self._payload(
            {"ssid": "MyNet", "name": "MyNet", "security": "WPA2"},
            self._profile(key_mgmt="wpa-psk", psk="hunter2"))
        self.assertIn("T:WPA", payload)
        self.assertIn("S:MyNet", payload)
        self.assertIn("P:hunter2", payload)

    def test_open_network_uses_nopass_and_omits_password(self):
        payload = self._payload(
            {"ssid": "Cafe", "name": "Cafe", "security": ""},
            self._profile())
        self.assertIn("T:nopass", payload)
        self.assertNotIn("P:", payload)

    def test_wep_network_uses_wep_key(self):
        payload = self._payload(
            {"ssid": "Old", "name": "Old", "security": "WEP"},
            self._profile(key_mgmt="none", wep_key="abcde"))
        self.assertIn("T:WEP", payload)
        self.assertIn("P:abcde", payload)

    def test_hidden_network_sets_flag(self):
        payload = self._payload(
            {"ssid": "Sneaky", "name": "Sneaky", "security": "WPA2"},
            self._profile(key_mgmt="wpa-psk", psk="hunter22", hidden=True))
        self.assertIn("H:true;", payload)

    def test_visible_network_omits_hidden_flag(self):
        payload = self._payload(
            {"ssid": "MyNet", "name": "MyNet", "security": "WPA2"},
            self._profile(key_mgmt="wpa-psk", psk="hunter2"))
        self.assertNotIn("H:", payload)

    def test_enterprise_profile_exits(self):
        with patch("shutil.which", return_value="/usr/bin/qrencode"), \
             patch.object(wifi, "get_active_connection", return_value={
                 "ssid": "Corp", "name": "Corp", "security": "WPA2"}), \
             patch.object(wifi, "get_security_profile",
                          return_value=self._profile(key_mgmt="wpa-eap")):
            with self.assertRaises(SystemExit):
                wifi.cmd_share()

    def test_enterprise_scan_security_exits(self):
        with patch("shutil.which", return_value="/usr/bin/qrencode"), \
             patch.object(wifi, "get_active_connection", return_value={
                 "ssid": "Corp", "name": "Corp",
                 "security": "WPA2 802.1X"}), \
             patch.object(wifi, "get_security_profile",
                          return_value=self._profile()):
            with self.assertRaises(SystemExit):
                wifi.cmd_share()

    def test_special_chars_escaped_in_payload(self):
        payload = self._payload(
            {"ssid": "My;Net", "name": "My;Net", "security": "WPA2"},
            self._profile(key_mgmt="wpa-psk", psk="pa;ss"))
        self.assertIn(r"S:My\;Net", payload)
        self.assertIn(r"P:pa\;ss", payload)

    def test_not_connected_exits(self):
        with patch("shutil.which", return_value="/usr/bin/qrencode"), \
             patch.object(wifi, "get_active_connection", return_value=None):
            with self.assertRaises(SystemExit):
                wifi.cmd_share()

    def test_missing_qrencode_exits(self):
        with patch("shutil.which", return_value=None):
            with self.assertRaises(SystemExit):
                wifi.cmd_share()


class TestConnectWithPassword(unittest.TestCase):
    @patch("builtins.input", return_value="hunter2")
    @patch.object(wifi.subprocess, "run")
    def test_password_via_stdin_not_argv(self, mock_run, _mock_input):
        """The password goes to nmcli on stdin (--ask), never argv."""
        mock_run.return_value = MagicMock(returncode=0, stdout="", stderr="")
        wifi._connect_with_password("MyNet")
        cmd = mock_run.call_args[0][0]
        self.assertNotIn("hunter2", cmd)
        self.assertIn("--ask", cmd)
        self.assertEqual(mock_run.call_args[1]["input"], "hunter2\n")


if __name__ == "__main__":
    unittest.main()
