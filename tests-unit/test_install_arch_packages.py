"""Tests for scripts/install_arch_packages.py's [multilib] handling."""

import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent.parent / "scripts"))

import install_arch_packages as iap

# Tail of Arch's stock /etc/pacman.conf.
STOCK = """[extra]
Include = /etc/pacman.d/mirrorlist

# If you want to run 32 bit applications on your x86_64 system,
# enable the multilib repositories as required here.

#[multilib-testing]
#Include = /etc/pacman.d/mirrorlist

#[multilib]
#Include = /etc/pacman.d/mirrorlist

# An example of a custom package repository.
#[custom]
#SigLevel = Optional TrustAll
#Server = file:///home/custompkgs
"""


class TestMultilibEnabledText(unittest.TestCase):
    def test_uncomments_only_multilib(self):
        out = iap.multilib_enabled_text(STOCK)
        self.assertIn("\n[multilib]\nInclude = /etc/pacman.d/mirrorlist\n", out)
        self.assertIn("#[multilib-testing]\n#Include = /etc/pacman.d/mirrorlist\n", out)
        self.assertIn("#[custom]\n#SigLevel", out)
        self.assertEqual(len(out.splitlines()), len(STOCK.splitlines()))

    def test_already_enabled_returns_none(self):
        enabled = iap.multilib_enabled_text(STOCK)
        self.assertIsNone(iap.multilib_enabled_text(enabled))

    def test_appends_when_header_missing(self):
        out = iap.multilib_enabled_text("[core]\nInclude = /etc/pacman.d/mirrorlist\n")
        self.assertTrue(out.endswith("\n[multilib]\nInclude = /etc/pacman.d/mirrorlist\n"))
        self.assertTrue(out.startswith("[core]\n"))


if __name__ == "__main__":
    unittest.main()
