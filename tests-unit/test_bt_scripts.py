"""Tests for the generic Bluetooth bar module and menu (poly-bluetooth,
rofi-bluetooth). Neither may know about any particular device."""

import os
import re
import unittest
from unittest.mock import patch

from helpers import import_script, get_script_path

POLY_PATH = get_script_path('poly-bluetooth')
ROFI_PATH = get_script_path('rofi-bluetooth')
SCRIPTS_DIR = os.path.dirname(POLY_PATH)

SPEAKER = "AA:BB:CC:00:00:01"
KEYBOARD = "AA:BB:CC:00:00:02"

INFO = {
    SPEAKER: f"""Device {SPEAKER} (public)
\tName: Speaker
\tIcon: audio-card
\tPaired: yes
\tConnected: yes
\tBattery Percentage: 0x50 (80)
""",
    KEYBOARD: f"""Device {KEYBOARD} (random)
\tName: Keys
\tIcon: input-keyboard
\tPaired: yes
\tConnected: yes
""",
}


def device(mac, name, connected, icon="audio-card", battery=None):
    return {"mac": mac, "name": name, "connected": connected, "paired": True,
            "trusted": True, "icon": icon, "battery": battery, "profile": ""}


class TestPolyBluetooth(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.script = import_script(POLY_PATH)

    def output(self, connected):
        def fake(*args):
            if args == ("devices", "Connected"):
                return "".join(f"Device {mac} x\n" for mac in connected)
            return INFO[args[1]]
        with patch.object(self.script, "bluetoothctl", fake), \
                patch("builtins.print") as mock_print:
            self.script.main()
        return mock_print.call_args[0][0]

    def test_nothing_connected_prints_nothing(self):
        self.assertEqual(self.output([]), "")

    def test_battery_is_shown_when_reported(self):
        self.assertEqual(self.output([SPEAKER]), "🔊 80%")

    def test_no_battery_shows_only_the_icon(self):
        self.assertEqual(self.output([KEYBOARD]), "⌨")

    def test_every_connected_device_is_shown(self):
        self.assertEqual(self.output([SPEAKER, KEYBOARD]), "🔊 80%  ⌨")

    def test_unknown_device_type_falls_back(self):
        self.assertEqual(self.script.device_label("\tConnected: yes\n"),
                         self.script.FALLBACK_ICON)

    def test_bluetoothctl_timeout_is_empty(self):
        import subprocess
        with patch("subprocess.run",
                   side_effect=subprocess.TimeoutExpired("bluetoothctl", 1)):
            self.assertEqual(self.script.bluetoothctl("show"), "")


class TestRofiBluetooth(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.script = import_script(ROFI_PATH)

    def test_powered_off_offers_only_power_on(self):
        self.assertEqual(self.script.build_entries(False, [], {}),
                         [("Bluetooth On", ["bt", "toggle"])])

    def test_disconnected_device_can_be_connected(self):
        entries = dict(self.script.build_entries(
            True, [device(SPEAKER, "Speaker", False)], {}))
        self.assertEqual(entries["Connect Speaker"], ["bt", "connect", SPEAKER])
        self.assertNotIn("Disconnect Speaker", entries)

    def test_connected_device_entries(self):
        entries = dict(self.script.build_entries(
            True, [device(SPEAKER, "Speaker", True, battery=80)],
            {SPEAKER: [("off", "Off"), ("a2dp-sink", "High Fidelity Playback"),
                       ("headset-head-unit", "Headset Head Unit")]}))
        self.assertEqual(entries["Disconnect Speaker (80%)"],
                         ["bt", "disconnect", SPEAKER])
        self.assertEqual(entries["Reconnect Speaker"], ["bt", "reconnect", SPEAKER])
        self.assertEqual(entries["Profile Speaker: a2dp-sink"],
                         ["bt", "profile", "a2dp-sink", SPEAKER])
        self.assertNotIn("Profile Speaker: off", entries)
        self.assertNotIn("Connect Speaker", entries)

    def test_connected_devices_come_first_and_power_off_last(self):
        labels = [label for label, _ in self.script.build_entries(
            True, [device(SPEAKER, "Speaker", False),
                   device(KEYBOARD, "Keys", True, icon="input-keyboard")], {})]
        self.assertEqual(labels, ["Disconnect Keys", "Reconnect Keys",
                                  "Connect Speaker", "Bluetooth Off"])

    def test_same_name_devices_get_distinct_labels(self):
        entries = self.script.build_entries(
            True, [device(SPEAKER, "Twin", False), device(KEYBOARD, "Twin", False)], {})
        labels = [label for label, _ in entries]
        self.assertEqual(len(labels), len(set(labels)))
        self.assertIn(f"Connect Twin ({SPEAKER})", labels)

    def test_last_line_strips_colors_and_mark(self):
        self.assertEqual(self.script.last_line(
            "\033[0;36m▸\033[0m Connecting...\n\033[0;32m✓\033[0m Connected to Speaker\n\n"),
            "Connected to Speaker")
        self.assertEqual(self.script.last_line(""), "")

    def test_loads_the_bt_script(self):
        self.assertTrue(hasattr(self.script.load_bt(), "get_devices"))


class TestNoHardcodedDevices(unittest.TestCase):
    def test_no_mac_addresses_in_bluetooth_scripts(self):
        mac = re.compile(r"\b(?:[0-9A-Fa-f]{2}:){5}[0-9A-Fa-f]{2}\b")
        for name in os.listdir(SCRIPTS_DIR):
            if "bluetooth" not in name:
                continue
            with open(os.path.join(SCRIPTS_DIR, name)) as f:
                self.assertIsNone(mac.search(f.read()), name)


if __name__ == '__main__':
    unittest.main()
