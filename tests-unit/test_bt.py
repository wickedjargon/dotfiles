"""Tests for bt: which devices count as paired, scan output, pair by name."""

import io
import subprocess
import unittest
from contextlib import redirect_stderr, redirect_stdout
from unittest.mock import patch

from helpers import import_script, get_bin_path

bt = import_script(get_bin_path('bt'))

SPEAKER = ("AA:BB:CC:00:00:01", "MINIROLL")
LIGHT = ("AA:BB:CC:00:00:02", "Flash-020A")
NAMELESS = ("45:2E:DB:B5:89:9B", "45-2E-DB-B5-89-9B")
HEADSET = ("AA:BB:CC:00:00:03", "Headset")   # the paired one

KNOWN = [NAMELESS, SPEAKER, LIGHT, HEADSET]
PAIRED = [HEADSET]


def fake_bluetoothctl(known=KNOWN, paired=PAIRED):
    """bluetoothctl stand-in answering `devices` and `devices Paired`."""
    def fake(*args, timeout=5):
        if args[0] == "devices":
            rows = paired if args[1:] == ("Paired",) else known
            out = "".join(f"Device {mac} {name}\n" for mac, name in rows)
            return subprocess.CompletedProcess(args, 0, out, "")
        if args[0] == "show":
            return subprocess.CompletedProcess(args, 0, "\tPowered: yes\n", "")
        return subprocess.CompletedProcess(args, 0, "", "")
    return fake


class TestDeviceListing(unittest.TestCase):
    def test_list_devices_parses_names_with_spaces(self):
        with patch.object(bt, "bluetoothctl",
                          fake_bluetoothctl(known=[("AA:BB:CC:00:00:09", "My Ear (1)")])):
            self.assertEqual(bt.list_devices(), [("AA:BB:CC:00:00:09", "My Ear (1)")])

    def test_get_devices_is_only_the_paired_ones(self):
        with patch.object(bt, "bluetoothctl", fake_bluetoothctl()):
            self.assertEqual([d["mac"] for d in bt.get_devices()], [HEADSET[0]])

    def test_is_named(self):
        self.assertFalse(bt.is_named(*NAMELESS))
        self.assertTrue(bt.is_named(*SPEAKER))


class TestScan(unittest.TestCase):
    def scan_output(self, args):
        out = io.StringIO()
        with patch.object(bt, "bluetoothctl", fake_bluetoothctl()), \
                patch.object(bt, "scan"), redirect_stdout(out):
            bt.cmd_scan(args)
        return out.getvalue()

    def test_only_really_paired_devices_are_tagged(self):
        lines = self.scan_output([]).splitlines()
        tagged = [line for line in lines if "(paired)" in line]
        self.assertEqual(len(tagged), 1)
        self.assertIn("Headset", tagged[0])

    def test_nameless_devices_are_hidden_and_counted(self):
        out = self.scan_output([])
        self.assertNotIn(NAMELESS[0], out)
        self.assertIn("MINIROLL", out)
        self.assertIn("1 without a name hidden", out)

    def test_scan_all_shows_nameless_devices(self):
        out = self.scan_output(["all"])
        self.assertIn(NAMELESS[0], out)
        self.assertNotIn("hidden", out)

    def test_unknown_argument_is_refused(self):
        with self.assertRaises(SystemExit), redirect_stderr(io.StringIO()):
            bt.cmd_scan(["everything"])


class TestPairByName(unittest.TestCase):
    paired_macs = {HEADSET[0]}

    def test_name_match_ignores_case(self):
        self.assertEqual(bt.match_unpaired("miniroll", KNOWN, self.paired_macs),
                         [SPEAKER])

    def test_partial_name_matches(self):
        self.assertEqual(bt.match_unpaired("flash", KNOWN, self.paired_macs), [LIGHT])

    def test_exact_name_wins_over_partial(self):
        known = [("AA:BB:CC:00:00:05", "Buds"), ("AA:BB:CC:00:00:06", "Buds Pro")]
        self.assertEqual(bt.match_unpaired("buds", known, set()), [known[0]])

    def test_paired_and_nameless_devices_never_match(self):
        self.assertEqual(bt.match_unpaired("headset", KNOWN, self.paired_macs), [])
        self.assertEqual(bt.match_unpaired("45-2e", KNOWN, self.paired_macs), [])

    def test_known_device_resolves_without_scanning(self):
        with patch.object(bt, "bluetoothctl", fake_bluetoothctl()), \
                patch.object(bt, "scan") as scan:
            self.assertEqual(bt.resolve_pair_target("miniroll"), SPEAKER[0])
        scan.assert_not_called()

    def test_unknown_device_is_found_by_one_scan(self):
        state = {"known": [HEADSET]}

        def fake(*args, timeout=5):
            return fake_bluetoothctl(known=state["known"])(*args)

        def found_by_scan(seconds=5):
            state["known"] = KNOWN

        with patch.object(bt, "bluetoothctl", fake), \
                patch.object(bt, "scan", side_effect=found_by_scan) as scan:
            self.assertEqual(bt.resolve_pair_target("miniroll"), SPEAKER[0])
        scan.assert_called_once()

    def test_no_match_after_scan_fails(self):
        with patch.object(bt, "bluetoothctl", fake_bluetoothctl()), \
                patch.object(bt, "scan") as scan, \
                self.assertRaises(SystemExit), redirect_stderr(io.StringIO()):
            bt.resolve_pair_target("nonesuch")
        scan.assert_called_once()

    def test_ambiguous_name_fails_and_lists_the_matches(self):
        known = [("AA:BB:CC:00:00:05", "Buds A"), ("AA:BB:CC:00:00:06", "Buds B")]
        err = io.StringIO()
        with patch.object(bt, "bluetoothctl", fake_bluetoothctl(known=known, paired=[])), \
                patch.object(bt, "scan"), \
                self.assertRaises(SystemExit), redirect_stderr(err):
            bt.resolve_pair_target("buds")
        self.assertIn("Buds A", err.getvalue())
        self.assertIn("Buds B", err.getvalue())

    def pair(self, args, devices=()):
        calls = []

        def fake(*a, timeout=5):
            calls.append(a)
            if a[0] == "info":
                return subprocess.CompletedProcess(
                    a, 0, "\tName: MINIROLL\n\tPaired: yes\n", "")
            return fake_bluetoothctl()(*a)

        out = io.StringIO()
        with patch.object(bt, "bluetoothctl", fake), patch.object(bt, "scan"), \
                redirect_stdout(out), redirect_stderr(out):
            bt.cmd_pair(list(devices), args)
        return calls, out.getvalue()

    def test_pair_by_name_pairs_the_resolved_address(self):
        calls, out = self.pair(["MINIROLL"])
        self.assertIn(("pair", SPEAKER[0]), calls)
        self.assertIn(("trust", SPEAKER[0]), calls)
        self.assertIn("Paired with MINIROLL", out)

    def test_pair_by_address_still_works_in_any_case(self):
        calls, _ = self.pair([SPEAKER[0].lower()])
        self.assertIn(("pair", SPEAKER[0]), calls)

    def test_already_paired_name_is_reported(self):
        paired = [{"mac": HEADSET[0], "name": "Headset"}]
        with self.assertRaises(SystemExit):
            _, out = self.pair(["headset"], devices=paired)


class TestPairingIsSaved(unittest.TestCase):
    """A pairing must be bonded (saved), or it is lost on disconnect."""

    def pair(self, pairable, info):
        calls = []

        def fake(*a, timeout=5):
            calls.append(a)
            if a[0] == "show":
                return subprocess.CompletedProcess(
                    a, 0, f"\tPowered: yes\n\tPairable: {pairable}\n", "")
            if a[0] == "info":
                return subprocess.CompletedProcess(a, 0, info, "")
            return subprocess.CompletedProcess(a, 0, "", "")

        out = io.StringIO()
        with patch.object(bt, "bluetoothctl", fake), \
                redirect_stdout(out), redirect_stderr(out):
            try:
                bt.pair_device(SPEAKER[0])
            except SystemExit:
                out.write("EXIT")
        return calls, out.getvalue()

    BONDED = "\tName: MINIROLL\n\tPaired: yes\n\tBonded: yes\n"

    def test_adapter_is_made_pairable_before_pairing(self):
        calls, _ = self.pair("no", self.BONDED)
        self.assertLess(calls.index(("pairable", "on")),
                        calls.index(("pair", SPEAKER[0])))

    def test_pairable_adapter_is_left_alone(self):
        calls, _ = self.pair("yes", self.BONDED)
        self.assertNotIn(("pairable", "on"), calls)

    def test_unsaved_pairing_is_an_error(self):
        _, out = self.pair("yes", "\tName: MINIROLL\n\tPaired: yes\n\tBonded: no\n")
        self.assertIn("not saved", out)
        self.assertIn("EXIT", out)

    def test_bluez_without_bonded_property_is_accepted(self):
        _, out = self.pair("yes", "\tName: MINIROLL\n\tPaired: yes\n")
        self.assertIn("Paired with MINIROLL", out)


class TestConnect(unittest.TestCase):
    def connect(self, args, devices, info_paired=True):
        calls = []

        def fake(*a, timeout=5):
            calls.append(a)
            if a[0] == "info":
                paired = "yes" if info_paired else "no"
                return subprocess.CompletedProcess(
                    a, 0, f"\tName: MINIROLL\n\tIcon: input-keyboard\n"
                          f"\tPaired: {paired}\n\tConnected: yes\n", "")
            return fake_bluetoothctl()(*a)

        out = io.StringIO()
        with patch.object(bt, "bluetoothctl", fake), patch.object(bt, "scan"), \
                patch.object(bt, "refresh_polybar"), patch("time.sleep"), \
                redirect_stdout(out), redirect_stderr(out):
            try:
                bt.cmd_connect(devices, args)
            except SystemExit:
                out.write("EXIT")
        return calls, out.getvalue()

    def paired(self, connected):
        return [{"mac": HEADSET[0], "name": "Headset", "connected": connected,
                 "paired": True, "trusted": True, "icon": "input-keyboard",
                 "battery": None, "profile": ""}]

    def test_unpaired_device_is_paired_then_connected(self):
        calls, out = self.connect(["MINIROLL"], self.paired(False))
        self.assertLess(calls.index(("pair", SPEAKER[0])),
                        calls.index(("connect", SPEAKER[0])))
        self.assertIn("Connected to MINIROLL", out)

    def test_unpaired_address_is_paired_then_connected(self):
        calls, _ = self.connect([SPEAKER[0].lower()], self.paired(False))
        self.assertIn(("pair", SPEAKER[0]), calls)
        self.assertIn(("connect", SPEAKER[0]), calls)

    def test_paired_device_is_not_paired_again(self):
        calls, out = self.connect(["headset"], self.paired(False))
        self.assertNotIn("pair", [c[0] for c in calls])
        self.assertIn(("connect", HEADSET[0]), calls)

    def test_already_connected_device_says_so(self):
        calls, out = self.connect(["headset"], self.paired(True))
        self.assertIn("already connected", out)
        self.assertNotIn("connect", [c[0] for c in calls])

    def test_failed_pairing_stops_before_connecting(self):
        calls, out = self.connect(["MINIROLL"], self.paired(False), info_paired=False)
        self.assertIn("EXIT", out)
        self.assertNotIn("connect", [c[0] for c in calls])


if __name__ == '__main__':
    unittest.main()
