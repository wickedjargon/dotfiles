"""Tests for .local/scripts/bspwm-deck (Super+R): which windows deck hides,
and that leaving deck only brings back the windows deck hid."""

import json
import os
from unittest.mock import patch

import pytest

from helpers import get_script_path, import_script

deck = import_script(get_script_path("bspwm-deck"))


def win(i, hidden=False):
    return {"id": i, "client": {}, "hidden": hidden}


def split(a, b, i=0):
    return {"id": i, "client": None, "hidden": False, "firstChild": a, "secondChild": b}


def desktop(root, focused, layout="tiled", did=7):
    return {"id": did, "userLayout": layout, "layout": layout,
            "root": root, "focusedNodeId": focused}


# master 1 on the left; stack 2, 3, 4 on the right
TREE = split(win(1), split(win(2), split(win(3), win(4))))


class TestPlan:
    def test_hides_the_other_stack_windows(self):
        assert deck.plan_deck(desktop(TREE, focused=3)) == [2, 4]

    def test_focus_on_master_does_nothing(self):
        assert deck.plan_deck(desktop(TREE, focused=1)) == []

    def test_only_tiled(self):
        assert deck.plan_deck(desktop(TREE, focused=3, layout="monocle")) == []

    def test_master_side_with_two_windows_stays(self):
        # The old version took @/1 as one window; with two on the master
        # side it hid one of them.
        root = split(split(win(1), win(5)), split(win(2), win(3)))
        assert deck.plan_deck(desktop(root, focused=3)) == [2]

    def test_already_hidden_windows_are_not_claimed(self):
        root = split(win(1), split(win(2, hidden=True), split(win(3), win(4))))
        assert deck.plan_deck(desktop(root, focused=3)) == [4]

    def test_single_window(self):
        assert deck.plan_deck(desktop(win(1), focused=1)) == []

    def test_empty_desktop(self):
        assert deck.plan_deck(desktop(None, focused=None)) == []


@pytest.fixture
def bspwm(tmp_path, monkeypatch):
    """A fake bspwm: one desktop tree, and a log of bspc commands."""
    monkeypatch.setattr(deck, "STATE_DIR", tmp_path / "state")
    world = {"desktop": desktop(TREE, focused=3), "calls": []}

    def apply(args):
        world["calls"].append(list(args))
        node, _, flag = args[1], args[2], args[3]
        hide = flag == "hidden=on"

        def walk(n):
            if not n:
                return
            if n.get("client") is not None and deck.node_hex(n["id"]) == node:
                n["hidden"] = hide
            walk(n.get("firstChild")); walk(n.get("secondChild"))
        walk(world["desktop"]["root"])

    monkeypatch.setattr(deck, "query_desktop",
                        lambda: json.loads(json.dumps(world["desktop"])))
    monkeypatch.setattr(deck, "bspc", lambda *a: apply(a))
    return world


def hidden(world):
    return sorted(w for w, h in deck.windows(world["desktop"]["root"]) if h)


class TestToggle:
    def test_deck_then_toggle_back(self, bspwm):
        deck.main(["bspwm-deck"])
        assert hidden(bspwm) == [2, 4]
        deck.main(["bspwm-deck"])
        assert hidden(bspwm) == []

    def test_layout_keys_end_deck(self, bspwm):
        # Super+R, then Super+G/Super+T run `bspwm-deck off` first.
        deck.main(["bspwm-deck"])
        bspwm["desktop"]["userLayout"] = "monocle"
        deck.main(["bspwm-deck", "off"])
        assert hidden(bspwm) == []

    def test_off_without_deck_does_nothing(self, bspwm):
        deck.main(["bspwm-deck", "off"])
        assert bspwm["calls"] == []

    def test_leaves_windows_hidden_by_others_alone(self, bspwm):
        bspwm["desktop"]["root"] = split(
            win(1), split(win(2), split(win(3), win(9, hidden=True))))
        deck.main(["bspwm-deck"])      # hides 2 only (9 was already hidden)
        deck.main(["bspwm-deck"])
        assert hidden(bspwm) == [9]

    def test_closed_window_is_skipped(self, bspwm):
        deck.main(["bspwm-deck"])
        bspwm["desktop"]["root"] = split(win(1), split(win(3), win(4, hidden=True)))
        bspwm["calls"].clear()
        deck.main(["bspwm-deck"])      # window 2 was closed meanwhile
        assert [c[1] for c in bspwm["calls"]] == [deck.node_hex(4)]
        assert not deck.read_state(7)


def test_node_hex_matches_bspc():
    assert deck.node_hex(65011899) == "0x03E000BB"
