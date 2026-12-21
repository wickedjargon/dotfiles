"""Tests for the theme toggle script."""

import configparser
import json
import os
import subprocess
from pathlib import Path

import pytest
from helpers import get_bin_path, import_script

# Import the theme script as a module
theme_mod = import_script(get_bin_path("theme"))


@pytest.fixture
def fake_home(tmp_path, monkeypatch):
    """Create a fake HOME with all theme config files pre-populated (dark defaults)."""
    home = tmp_path / "home"
    home.mkdir()

    # .gtkrc-2.0
    (home / ".gtkrc-2.0").write_text('gtk-theme-name = "Arc-Dark"\n')

    # gtk-3.0
    gtk3 = home / ".config" / "gtk-3.0"
    gtk3.mkdir(parents=True)
    (gtk3 / "settings.ini").write_text(
        "[Settings]\ngtk-theme-name=Arc-Dark\ngtk-application-prefer-dark-theme=true\n"
    )

    # gtk-4.0
    gtk4 = home / ".config" / "gtk-4.0"
    gtk4.mkdir(parents=True)
    (gtk4 / "settings.ini").write_text(
        "[Settings]\ngtk-theme-name=Arc-Dark\ngtk-application-prefer-dark-theme=true\n"
    )

    # qt5ct
    qt5 = home / ".config" / "qt5ct"
    qt5.mkdir(parents=True)
    (qt5 / "qt5ct.conf").write_text("[Appearance]\nstyle=kvantum-dark\n")

    # qt6ct
    qt6 = home / ".config" / "qt6ct"
    qt6.mkdir(parents=True)
    (qt6 / "qt6ct.conf").write_text("[Appearance]\nstyle=kvantum-dark\n")

    # Kvantum
    kv = home / ".config" / "Kvantum"
    kv.mkdir(parents=True)
    (kv / "kvantum.kvconfig").write_text("[General]\ntheme=KvArcDark\n")

    # Polybar
    polybar = home / ".config" / "polybar"
    polybar.mkdir(parents=True)
    (polybar / "config.ini").write_text(
        "[colors]\nbackground = #01010A\nforeground = #ffffff\n\n"
        "[bar/mybar]\nbackground = ${colors.background}\nforeground = ${colors.foreground}\n"
    )
    (polybar / "bspwm_custom.sh").write_text(
        "#!/bin/sh\n"
        'COLOR_FOCUSED_UNDERLINE="#FFFFFF"\n'
        'COLOR_FOREGROUND="#B3B3B3"\n'
        'COLOR_EMPTY="#4D4D4D"\n'
        'COLOR_URGENT="#A5492F"\n'
    )

    # BSPWM
    bspwm = home / ".config" / "bspwm"
    bspwm.mkdir(parents=True)
    (bspwm / "bspwmrc").write_text(
        "#!/bin/sh\n"
        'bspc config normal_border_color  "#222222"\n'
        'bspc config active_border_color  "#222222"\n'
        'bspc config focused_border_color "#8b1a1a"\n'
        'bspc config presel_feedback_color  "#8b1a1a"\n'
    )

    # XOB
    xob = home / ".config" / "xob"
    xob.mkdir(parents=True)
    (xob / "styles.cfg.in").write_text(
        "default = {\n"
        "    color = {\n"
        "        normal = {\n"
        '            fg = "#ffffff";\n'
        '            bg = "#000000";\n'
        '            border = "#222222";\n'
        "        };\n"
        "        alt = {\n"
        '            fg = "#555555";\n'
        '            bg = "#000000";\n'
        '            border = "#222222";\n'
        "        };\n"
        "        overflow = {\n"
        '            fg = "#8b1a1a";\n'
        '            bg = "#000000";\n'
        '            border = "#8b1a1a";\n'
        "        };\n"
        "        altoverflow = {\n"
        '            fg = "#550000";\n'
        '            bg = "#000000";\n'
        '            border = "#550000";\n'
        "        };\n"
        "    };\n"
        "};\n"
    )

    # Dunst
    dunst = home / ".config" / "dunst"
    dunst.mkdir(parents=True)
    (dunst / "dunstrc").write_text(
        "[global]\n"
        "    font = Monospace 10\n\n"
        "[urgency_low]\n"
        '    background = "#000000"\n'
        '    frame_color = "#000000"\n'
        '    foreground = "#ffffff"\n'
        "    timeout = 5\n\n"
        "[urgency_normal]\n"
        '    background = "#000000"\n'
        '    frame_color = "#000000"\n'
        '    foreground = "#ffffff"\n'
        "    timeout = 5\n\n"
        "[urgency_critical]\n"
        '    background = "#660000"\n'
        '    frame_color = "#660000"\n'
        '    foreground = "#ffffff"\n'
    )

    # Dmenu
    dmenu = home / ".config" / "dmenu"
    dmenu.mkdir(parents=True)
    (dmenu / "config").write_text(
        '\nDMENU_BASIC_ARGS="-nb #000000 -nf #ffffff -sb #222222 -sf #ffffff -l 12"\n'
        'DMENU_FONT="monospace-10"\n'
    )

    # VS Code
    vscode = home / ".config" / "Code" / "User"
    vscode.mkdir(parents=True)
    (vscode / "settings.json").write_text(
        json.dumps(
            {
                "editor.minimap.enabled": False,
                "workbench.colorTheme": "GitHub Dark Colorblind (Beta)",
                "window.restoreWindows": "none",
            },
            indent=4,
        )
        + "\n"
    )

    # Alacritty
    alacritty = home / ".config" / "alacritty"
    alacritty.mkdir(parents=True)
    (alacritty / "alacritty.toml").write_text(
        "[colors]\n"
        "[colors.primary]\n"
        'background = "#0d0e1c"\n'
        'foreground = "#ebdbb2"\n\n'
        "[colors.normal]\n"
        'black   = "#1d2021"\n'
        'red     = "#cc241d"\n'
        'green   = "#98971a"\n'
        'yellow  = "#d79921"\n'
        'blue    = "#458588"\n'
        'magenta = "#b16286"\n'
        'cyan    = "#689d6a"\n'
        'white   = "#a89984"\n\n'
        "[colors.bright]\n"
        'black   = "#928374"\n'
        'red     = "#fb4934"\n'
        'green   = "#b8bb26"\n'
        'yellow  = "#fabd2f"\n'
        'blue    = "#83a598"\n'
        'magenta = "#d3869b"\n'
        'cyan    = "#8ec07c"\n'
        'white   = "#ebdbb2"\n'
    )

    # Rofi
    rofi = home / ".config" / "rofi"
    rofi.mkdir(parents=True)
    (rofi / "config.rasi").write_text(
        "* {\n"
        "    background:                  #000000;\n"
        "    foreground:                  #ffffff;\n"
        "    selected-background:         #222222;\n"
        "    selected-foreground:         #ffffff;\n"
        "    border-color:                #333333;\n"
        "    separator-color:             #333333;\n"
        "}\n"
    )

    # Calibre
    calibre = home / ".config" / "calibre"
    calibre.mkdir(parents=True)
    (calibre / "viewer-webengine.json").write_text(
        "{\n"
        '  "session_data": {\n'
        '    "current_color_scheme": "sepia-dark"\n'
        "  }\n"
        "}\n"
    )

    # Zathura
    zathura = home / ".config" / "zathura"
    zathura.mkdir(parents=True)
    (zathura / "zathurarc").write_text(
        "set recolor false\n"
        "set default-bg \\#0d0e1c\n"
        "set recolor-lightcolor \\#0d0e1c\n"
    )

    # Patch HOME in the module
    monkeypatch.setattr(theme_mod, "HOME", str(home))
    monkeypatch.setattr(theme_mod, "STATE_FILE", str(home / ".config" / "theme-mode"))

    return home


# ── Milestone 1 Tests ────────────────────────────────────────────────────────


class TestReadWriteState:
    def test_read_state_missing_file(self, tmp_path, monkeypatch):
        monkeypatch.setattr(theme_mod, "STATE_FILE", str(tmp_path / "nonexistent"))
        assert theme_mod.read_state() == "dark"

    def test_read_state_dark(self, tmp_path, monkeypatch):
        state_file = tmp_path / "theme-mode"
        state_file.write_text("dark\n")
        monkeypatch.setattr(theme_mod, "STATE_FILE", str(state_file))
        assert theme_mod.read_state() == "dark"

    def test_read_state_light(self, tmp_path, monkeypatch):
        state_file = tmp_path / "theme-mode"
        state_file.write_text("light\n")
        monkeypatch.setattr(theme_mod, "STATE_FILE", str(state_file))
        assert theme_mod.read_state() == "light"

    def test_read_state_invalid_defaults_dark(self, tmp_path, monkeypatch):
        state_file = tmp_path / "theme-mode"
        state_file.write_text("garbage\n")
        monkeypatch.setattr(theme_mod, "STATE_FILE", str(state_file))
        assert theme_mod.read_state() == "dark"

    def test_write_state(self, tmp_path, monkeypatch):
        state_file = tmp_path / "config" / "theme-mode"
        monkeypatch.setattr(theme_mod, "STATE_FILE", str(state_file))
        theme_mod.write_state("light")
        assert state_file.read_text().strip() == "light"


class TestGtkrc2:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_gtkrc2(theme_mod.THEMES["light"])
        content = (fake_home / ".gtkrc-2.0").read_text()
        assert 'gtk-theme-name = "Arc"' in content
        assert "Arc-Dark" not in content

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_gtkrc2(theme_mod.THEMES["light"])
        theme_mod.switch_gtkrc2(theme_mod.THEMES["dark"])
        content = (fake_home / ".gtkrc-2.0").read_text()
        assert 'gtk-theme-name = "Arc-Dark"' in content


class TestGtk3:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_gtk3(theme_mod.THEMES["light"])
        config = configparser.ConfigParser()
        config.read(str(fake_home / ".config" / "gtk-3.0" / "settings.ini"))
        assert config.get("Settings", "gtk-theme-name") == "Arc"
        assert config.get("Settings", "gtk-application-prefer-dark-theme") == "false"

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_gtk3(theme_mod.THEMES["light"])
        theme_mod.switch_gtk3(theme_mod.THEMES["dark"])
        config = configparser.ConfigParser()
        config.read(str(fake_home / ".config" / "gtk-3.0" / "settings.ini"))
        assert config.get("Settings", "gtk-theme-name") == "Arc-Dark"
        assert config.get("Settings", "gtk-application-prefer-dark-theme") == "true"


class TestGtk4:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_gtk4(theme_mod.THEMES["light"])
        config = configparser.ConfigParser()
        config.read(str(fake_home / ".config" / "gtk-4.0" / "settings.ini"))
        assert config.get("Settings", "gtk-theme-name") == "Arc"

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_gtk4(theme_mod.THEMES["light"])
        theme_mod.switch_gtk4(theme_mod.THEMES["dark"])
        config = configparser.ConfigParser()
        config.read(str(fake_home / ".config" / "gtk-4.0" / "settings.ini"))
        assert config.get("Settings", "gtk-theme-name") == "Arc-Dark"


class TestQt:
    def test_switch_qt5_to_light(self, fake_home):
        theme_mod.switch_qt(theme_mod.THEMES["light"], 5)
        config = configparser.ConfigParser()
        config.optionxform = str
        config.read(str(fake_home / ".config" / "qt5ct" / "qt5ct.conf"))
        assert config.get("Appearance", "style") == "kvantum"

    def test_switch_qt6_to_light(self, fake_home):
        theme_mod.switch_qt(theme_mod.THEMES["light"], 6)
        config = configparser.ConfigParser()
        config.optionxform = str
        config.read(str(fake_home / ".config" / "qt6ct" / "qt6ct.conf"))
        assert config.get("Appearance", "style") == "kvantum"

    def test_switch_qt5_to_dark(self, fake_home):
        theme_mod.switch_qt(theme_mod.THEMES["light"], 5)
        theme_mod.switch_qt(theme_mod.THEMES["dark"], 5)
        config = configparser.ConfigParser()
        config.optionxform = str
        config.read(str(fake_home / ".config" / "qt5ct" / "qt5ct.conf"))
        assert config.get("Appearance", "style") == "kvantum-dark"

    def test_switch_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "qt5ct" / "qt5ct.conf"))
        theme_mod.switch_qt(theme_mod.THEMES["light"], 5)


class TestKvantum:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_kvantum(theme_mod.THEMES["light"])
        config = configparser.ConfigParser()
        config.read(str(fake_home / ".config" / "Kvantum" / "kvantum.kvconfig"))
        assert config.get("General", "theme") == "KvArc"

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_kvantum(theme_mod.THEMES["light"])
        theme_mod.switch_kvantum(theme_mod.THEMES["dark"])
        config = configparser.ConfigParser()
        config.read(str(fake_home / ".config" / "Kvantum" / "kvantum.kvconfig"))
        assert config.get("General", "theme") == "KvArcDark"

    def test_switch_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "Kvantum" / "kvantum.kvconfig"))
        theme_mod.switch_kvantum(theme_mod.THEMES["light"])


# ── Milestone 2 Tests ────────────────────────────────────────────────────────


class TestPolybar:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_polybar(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "polybar" / "config.ini").read_text()
        assert "#E8E8EE" in content
        assert "#333333" in content
        assert "${colors.background}" in content

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_polybar(theme_mod.THEMES["light"])
        theme_mod.switch_polybar(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "polybar" / "config.ini").read_text()
        assert "#01010A" in content
        assert "#ffffff" in content

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "polybar" / "config.ini"))
        theme_mod.switch_polybar(theme_mod.THEMES["light"])


class TestPolybarBspwm:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_polybar_bspwm(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "polybar" / "bspwm_custom.sh").read_text()
        assert 'COLOR_FOCUSED_UNDERLINE="#333333"' in content
        assert 'COLOR_FOREGROUND="#555555"' in content
        assert 'COLOR_EMPTY="#BBBBBB"' in content

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_polybar_bspwm(theme_mod.THEMES["light"])
        theme_mod.switch_polybar_bspwm(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "polybar" / "bspwm_custom.sh").read_text()
        assert 'COLOR_FOCUSED_UNDERLINE="#FFFFFF"' in content
        assert 'COLOR_FOREGROUND="#B3B3B3"' in content
        assert 'COLOR_EMPTY="#4D4D4D"' in content


class TestBspwm:
    def test_switch_to_light(self, fake_home, monkeypatch):
        monkeypatch.setattr(theme_mod, "run_quiet", lambda cmd: None)
        theme_mod.switch_bspwm(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "bspwm" / "bspwmrc").read_text()
        assert '"#d0d0d0"' in content  # normal/active border
        assert '"#5294e2"' in content  # focused border (Arc blue)

    def test_switch_to_dark(self, fake_home, monkeypatch):
        monkeypatch.setattr(theme_mod, "run_quiet", lambda cmd: None)
        theme_mod.switch_bspwm(theme_mod.THEMES["light"])
        theme_mod.switch_bspwm(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "bspwm" / "bspwmrc").read_text()
        assert '"#222222"' in content


class TestXob:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_xob(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "xob" / "styles.cfg.in").read_text()
        assert '"#3584e4"' in content  # xob_fg light (Arc blue)
        assert '"#e0e0e1"' in content  # xob_bg light
        assert '"#d0d0d0"' in content  # xob_border light

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_xob(theme_mod.THEMES["light"])
        theme_mod.switch_xob(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "xob" / "styles.cfg.in").read_text()
        assert '"#5294e2"' in content
        assert '"#383C4A"' in content
        assert '"#2b2e39"' in content

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "xob" / "styles.cfg.in"))
        theme_mod.switch_xob(theme_mod.THEMES["light"])


class TestDunst:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_dunst(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "dunst" / "dunstrc").read_text()
        assert '"#E8E8EE"' in content
        assert '"#CCCCCC"' in content
        assert '"#333333"' in content

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_dunst(theme_mod.THEMES["light"])
        theme_mod.switch_dunst(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "dunst" / "dunstrc").read_text()
        assert '"#000000"' in content
        assert '"#ffffff"' in content

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "dunst" / "dunstrc"))
        theme_mod.switch_dunst(theme_mod.THEMES["light"])


class TestDmenu:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_dmenu(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "dmenu" / "config").read_text()
        assert "-nb #E8E8EE" in content
        assert "-nf #333333" in content
        assert "-sb #CCCCCC" in content
        assert "-sf #333333" in content

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_dmenu(theme_mod.THEMES["light"])
        theme_mod.switch_dmenu(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "dmenu" / "config").read_text()
        assert "-nb #000000" in content
        assert "-nf #ffffff" in content
        assert "-sb #222222" in content
        assert "-sf #ffffff" in content

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "dmenu" / "config"))
        theme_mod.switch_dmenu(theme_mod.THEMES["light"])


class TestAlacritty:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_alacritty(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "alacritty" / "alacritty.toml").read_text()
        assert '"#fbf1c7"' in content  # light bg
        assert '"#3c3836"' in content  # light fg

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_alacritty(theme_mod.THEMES["light"])
        theme_mod.switch_alacritty(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "alacritty" / "alacritty.toml").read_text()
        assert '"#000000"' in content  # dark bg
        assert '"#ebdbb2"' in content  # dark fg

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "alacritty" / "alacritty.toml"))
        theme_mod.switch_alacritty(theme_mod.THEMES["light"])


class TestRofi:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_rofi(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "rofi" / "config.rasi").read_text()
        assert "background:                  #E8E8EE" in content
        assert "foreground:                  #333333" in content
        assert "selected-background:         #CCCCCC" in content
        assert "border-color:                #AAAAAA" in content

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_rofi(theme_mod.THEMES["light"])
        theme_mod.switch_rofi(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "rofi" / "config.rasi").read_text()
        assert "background:                  #000000" in content
        assert "foreground:                  #ffffff" in content
        assert "selected-background:         #222222" in content
        assert "border-color:                #333333" in content

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "rofi" / "config.rasi"))
        theme_mod.switch_rofi(theme_mod.THEMES["light"])


class TestWallpaper:
    def test_switch_calls_convert_and_feh_light(self, fake_home, monkeypatch):
        calls = []

        def mock_run(cmd, **kwargs):
            calls.append(cmd)
            return subprocess.CompletedProcess(cmd, 0)

        monkeypatch.setattr(theme_mod.subprocess, "run", mock_run)
        theme_mod.switch_wallpaper(theme_mod.THEMES["light"])
        # The binary is magick (IM7) or convert (IM6), whichever exists
        assert any(c[0] in ("magick", "convert") and "#CCCCCC" in c[3]
                   for c in calls)
        assert any("feh" in c for c in calls)

    def test_switch_calls_convert_and_feh_dark(self, fake_home, monkeypatch):
        calls = []

        def mock_run(cmd, **kwargs):
            calls.append(cmd)
            return subprocess.CompletedProcess(cmd, 0)

        monkeypatch.setattr(theme_mod.subprocess, "run", mock_run)
        theme_mod.switch_wallpaper(theme_mod.THEMES["dark"])
        assert any(c[0] in ("magick", "convert") and "#000000" in c[3]
                   for c in calls)
        assert any("feh" in c for c in calls)


class TestCalibre:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_calibre(theme_mod.THEMES["light"])
        path = fake_home / ".config" / "calibre" / "viewer-webengine.json"
        settings = json.loads(path.read_text())
        assert settings["session_data"]["current_color_scheme"] == "sepia-light"

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_calibre(theme_mod.THEMES["light"])
        theme_mod.switch_calibre(theme_mod.THEMES["dark"])
        path = fake_home / ".config" / "calibre" / "viewer-webengine.json"
        settings = json.loads(path.read_text())
        assert settings["session_data"]["current_color_scheme"] == "sepia-dark"

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "calibre" / "viewer-webengine.json"))
        theme_mod.switch_calibre(theme_mod.THEMES["light"])

    def test_palette_light(self, fake_home):
        theme_mod.switch_calibre(theme_mod.THEMES["light"])
        path = fake_home / ".config" / "calibre" / "gui.json"
        assert json.loads(path.read_text())["color_palette"] == "light"

    def test_palette_dark_preserves_other_prefs(self, fake_home):
        path = fake_home / ".config" / "calibre" / "gui.json"
        path.write_text('{"ui_style": "system"}')
        theme_mod.switch_calibre(theme_mod.THEMES["dark"])
        prefs = json.loads(path.read_text())
        assert prefs["color_palette"] == "dark"
        assert prefs["ui_style"] == "system"

    def test_palette_unreadable_global_prefs_skipped(self, fake_home):
        path = fake_home / ".config" / "calibre" / "gui.json"
        path.write_text("not json{")
        theme_mod.switch_calibre(theme_mod.THEMES["dark"])
        assert path.read_text() == "not json{"


class TestZathura:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_zathura(theme_mod.THEMES["light"])
        content = (fake_home / ".config" / "zathura" / "zathurarc").read_text()
        assert "set default-bg \\#fbf1c7" in content
        assert "set recolor-lightcolor \\#fbf1c7" in content

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_zathura(theme_mod.THEMES["light"])
        theme_mod.switch_zathura(theme_mod.THEMES["dark"])
        content = (fake_home / ".config" / "zathura" / "zathurarc").read_text()
        assert "set default-bg \\#000000" in content
        assert "set recolor-lightcolor \\#000000" in content

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "zathura" / "zathurarc"))
        theme_mod.switch_zathura(theme_mod.THEMES["light"])

    def test_overlay_config_has_every_color(self, fake_home):
        """The shipped zathurarc must set every color the switcher rewrites,
        so no surface (e.g. the Tab index) falls back to zathura's default."""
        import shutil
        overlay = (Path(get_bin_path("theme")).parent.parent.parent
                   / ".config" / "zathura" / "zathurarc")
        dest = fake_home / ".config" / "zathura" / "zathurarc"
        shutil.copy(overlay, dest)
        theme_mod.switch_zathura(theme_mod.THEMES["dark"])
        content = dest.read_text()
        for key, role in theme_mod.ZATHURA_COLORS:
            color = theme_mod.THEMES["dark"][f"zathura_{role}"]
            assert f"set {key} \\{color}" in content, key
        assert "set recolor false" in content


# ── Milestone 3 Tests ────────────────────────────────────────────────────────


class TestVSCode:
    def test_switch_to_light(self, fake_home):
        theme_mod.switch_vscode(theme_mod.THEMES["light"])
        path = fake_home / ".config" / "Code" / "User" / "settings.json"
        settings = json.loads(path.read_text())
        assert settings["workbench.colorTheme"] == "GitHub Light Colorblind (Beta)"

    def test_switch_to_dark(self, fake_home):
        theme_mod.switch_vscode(theme_mod.THEMES["light"])
        theme_mod.switch_vscode(theme_mod.THEMES["dark"])
        path = fake_home / ".config" / "Code" / "User" / "settings.json"
        settings = json.loads(path.read_text())
        assert settings["workbench.colorTheme"] == "GitHub Dark Colorblind (Beta)"

    def test_preserves_other_settings(self, fake_home):
        theme_mod.switch_vscode(theme_mod.THEMES["light"])
        path = fake_home / ".config" / "Code" / "User" / "settings.json"
        settings = json.loads(path.read_text())
        assert settings["editor.minimap.enabled"] is False
        assert settings["window.restoreWindows"] == "none"

    def test_handles_comments(self, fake_home):
        """Comments must survive a theme switch (settings.json is JSONC)."""
        path = fake_home / ".config" / "Code" / "User" / "settings.json"
        path.write_text(
            "{\n"
            "    // leading comment\n"
            '    "workbench.colorTheme": "GitHub Dark Colorblind (Beta)", // inline\n'
            '    // "some.commented.setting": true\n'
            "}\n"
        )
        theme_mod.switch_vscode(theme_mod.THEMES["light"])
        text = path.read_text()
        # Value updated...
        assert '"workbench.colorTheme": "GitHub Light Colorblind (Beta)"' in text
        # ...and every comment preserved byte-for-byte.
        assert "// leading comment" in text
        assert "// inline" in text
        assert '// "some.commented.setting": true' in text

    def test_missing_config(self, fake_home):
        os.remove(str(fake_home / ".config" / "Code" / "User" / "settings.json"))
        theme_mod.switch_vscode(theme_mod.THEMES["light"])


# ── Integration Tests ────────────────────────────────────────────────────────


def _mock_system(monkeypatch):
    """Mock all system-dependent calls for integration tests."""
    monkeypatch.setattr(theme_mod, "switch_gsettings", lambda t: None)
    monkeypatch.setattr(theme_mod, "switch_wallpaper", lambda t: None)
    monkeypatch.setattr(theme_mod, "run_quiet", lambda cmd: None)
    monkeypatch.setattr(theme_mod, "restart_services", lambda: None)
    monkeypatch.setattr(theme_mod, "restart_xdg_portal", lambda: None)


class TestApplyTheme:
    def test_apply_light(self, fake_home, monkeypatch):
        _mock_system(monkeypatch)
        theme_mod.apply_theme("light")

        assert (fake_home / ".config" / "theme-mode").read_text().strip() == "light"

        content = (fake_home / ".gtkrc-2.0").read_text()
        assert "Arc" in content
        assert "Arc-Dark" not in content

        content = (fake_home / ".config" / "polybar" / "config.ini").read_text()
        assert "#E8E8EE" in content

        content = (fake_home / ".config" / "dmenu" / "config").read_text()
        assert "-nb #E8E8EE" in content

        path = fake_home / ".config" / "Code" / "User" / "settings.json"
        settings = json.loads(path.read_text())
        assert settings["workbench.colorTheme"] == "GitHub Light Colorblind (Beta)"

    def test_apply_dark(self, fake_home, monkeypatch):
        _mock_system(monkeypatch)
        theme_mod.apply_theme("light")
        theme_mod.apply_theme("dark")

        assert (fake_home / ".config" / "theme-mode").read_text().strip() == "dark"
        content = (fake_home / ".gtkrc-2.0").read_text()
        assert "Arc-Dark" in content

        content = (fake_home / ".config" / "polybar" / "config.ini").read_text()
        assert "#01010A" in content

        path = fake_home / ".config" / "Code" / "User" / "settings.json"
        settings = json.loads(path.read_text())
        assert settings["workbench.colorTheme"] == "GitHub Dark Colorblind (Beta)"

    def test_toggle_from_dark(self, fake_home, monkeypatch):
        _mock_system(monkeypatch)
        theme_mod.write_state("dark")
        current = theme_mod.read_state()
        mode = "light" if current == "dark" else "dark"
        theme_mod.apply_theme(mode)
        assert (fake_home / ".config" / "theme-mode").read_text().strip() == "light"

    def test_toggle_from_light(self, fake_home, monkeypatch):
        _mock_system(monkeypatch)
        theme_mod.write_state("light")
        current = theme_mod.read_state()
        mode = "light" if current == "dark" else "dark"
        theme_mod.apply_theme(mode)
        assert (fake_home / ".config" / "theme-mode").read_text().strip() == "dark"


# ── Layer 1: guardrails & verify ─────────────────────────────────────────────


class TestReplaceInFileMisses:
    """replace_in_file reports patterns that matched nothing (silent drift)."""

    def test_all_match_returns_zero(self, tmp_path):
        p = tmp_path / "f"
        p.write_text("background = #000000\n")
        misses = theme_mod.replace_in_file(
            str(p), [(r"(background = )#[0-9a-fA-F]+", r"\1#ffffff")]
        )
        assert misses == 0
        assert "#ffffff" in p.read_text()

    def test_no_match_returns_count(self, tmp_path):
        p = tmp_path / "f"
        p.write_text("nothing to see here\n")
        misses = theme_mod.replace_in_file(
            str(p),
            [
                (r"(background = )#[0-9a-fA-F]+", r"\1#ffffff"),
                (r"(foreground = )#[0-9a-fA-F]+", r"\1#000000"),
            ],
        )
        assert misses == 2

    def test_partial_match(self, tmp_path):
        p = tmp_path / "f"
        p.write_text("background = #000000\n")
        misses = theme_mod.replace_in_file(
            str(p),
            [
                (r"(background = )#[0-9a-fA-F]+", r"\1#ffffff"),
                (r"(foreground = )#[0-9a-fA-F]+", r"\1#000000"),
            ],
        )
        assert misses == 1


class TestVerify:
    """verify_theme detects configs left out of sync with the saved mode."""

    def test_in_sync_returns_zero(self, tmp_path, monkeypatch):
        p = tmp_path / "conf"
        p.write_text('theme "Arc-Dark" color #01010A\n')
        monkeypatch.setattr(
            theme_mod,
            "build_verify_checks",
            lambda theme: [("fake", str(p), ["Arc-Dark", "#01010A"])],
        )
        monkeypatch.setattr(theme_mod, "verify_gsettings", lambda theme: "skip")
        assert theme_mod.verify_theme("dark") == 0

    def test_drift_returns_one(self, tmp_path, monkeypatch):
        p = tmp_path / "conf"
        p.write_text('theme "Arc" color #E8E8EE\n')  # light values, verifying dark
        monkeypatch.setattr(
            theme_mod,
            "build_verify_checks",
            lambda theme: [("fake", str(p), ["Arc-Dark", "#01010A"])],
        )
        monkeypatch.setattr(theme_mod, "verify_gsettings", lambda theme: "skip")
        assert theme_mod.verify_theme("dark") == 1

    def test_case_insensitive_match(self, tmp_path, monkeypatch):
        p = tmp_path / "conf"
        p.write_text("color #01010a\n")  # lowercase in file
        monkeypatch.setattr(
            theme_mod,
            "build_verify_checks",
            lambda theme: [("fake", str(p), ["#01010A"])],  # uppercase expected
        )
        monkeypatch.setattr(theme_mod, "verify_gsettings", lambda theme: "skip")
        assert theme_mod.verify_theme("dark") == 0

    def test_missing_file_not_counted(self, tmp_path, monkeypatch):
        monkeypatch.setattr(
            theme_mod,
            "build_verify_checks",
            lambda theme: [("fake", str(tmp_path / "nope"), ["x"])],
        )
        monkeypatch.setattr(theme_mod, "verify_gsettings", lambda theme: "skip")
        assert theme_mod.verify_theme("dark") == 0

    def test_gsettings_drift_counted(self, tmp_path, monkeypatch):
        monkeypatch.setattr(theme_mod, "build_verify_checks", lambda theme: [])
        monkeypatch.setattr(theme_mod, "verify_gsettings", lambda theme: "drift")
        assert theme_mod.verify_theme("dark") == 1

    def test_build_checks_covers_switchers(self, fake_home):
        checks = theme_mod.build_verify_checks(theme_mod.THEMES["dark"])
        labels = {c[0] for c in checks}
        for expected in ("gtk-3.0", "qt5ct", "alacritty", "rofi", "zathura", "vscode"):
            assert expected in labels
        for _label, _path, expected_values in checks:
            assert expected_values  # never an empty expectation list


class TestSetIniValues:
    """set_ini_values must edit values without mangling the rest of the file."""

    def test_preserves_comments_and_other_sections(self, tmp_path):
        path = tmp_path / "settings.ini"
        path.write_text(
            "# top comment\n"
            "[Settings]\n"
            "gtk-theme-name=Arc-Dark\n"
            "; keep this comment\n"
            "other-key=1\n"
            "\n"
            "[Other]\n"
            "x=2\n"
        )
        theme_mod.set_ini_values(
            str(path), "Settings",
            {"gtk-theme-name": "Arc", "new-key": "yes"},
        )
        content = path.read_text()
        assert "# top comment" in content
        assert "; keep this comment" in content
        assert "other-key=1" in content

        config = configparser.ConfigParser()
        config.read(str(path))
        assert config.get("Settings", "gtk-theme-name") == "Arc"
        assert config.get("Settings", "new-key") == "yes"
        assert config.get("Other", "x") == "2"

    def test_preserves_spacing_style(self, tmp_path):
        path = tmp_path / "qt5ct.conf"
        path.write_text("[Appearance]\nstyle = kvantum-dark\n")
        theme_mod.set_ini_values(str(path), "Appearance", {"style": "kvantum"})
        assert "style = kvantum\n" in path.read_text()

    def test_creates_missing_file_and_section(self, tmp_path):
        path = tmp_path / "new.ini"
        theme_mod.set_ini_values(str(path), "General", {"theme": "KvArc"})
        config = configparser.ConfigParser()
        config.read(str(path))
        assert config.get("General", "theme") == "KvArc"
