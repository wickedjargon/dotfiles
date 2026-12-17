"""deploy.py must give the user ownership of what it creates in home, and
nothing else. A recursive chown of home broke archbox: rootless podman
storage under ~/.local/share/containers must keep its subordinate-uid owners.
"""

import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

sys.path.append(str(Path(__file__).parent.parent))

import deploy_lib

FAKE_PW = SimpleNamespace(pw_uid=1000, pw_gid=1000, pw_dir="/unused")


@patch("pwd.getpwnam", return_value=FAKE_PW)
class TestChownPathsToUser(unittest.TestCase):
    @patch("os.lchown")
    def test_file_and_parents_up_to_home_only(self, mock_lchown, _pw):
        home = Path("/home/u")
        deploy_lib.chown_paths_to_user([home / ".config/a/b.conf"], "u", home)
        chowned = {c.args[0] for c in mock_lchown.call_args_list}
        self.assertEqual(chowned, {
            home / ".config/a/b.conf", home / ".config/a", home / ".config", home,
        })

    @patch("os.lchown")
    def test_path_outside_home_gets_no_parents(self, mock_lchown, _pw):
        deploy_lib.chown_paths_to_user([Path("/tmp/x")], "u", Path("/home/u"))
        self.assertEqual([c.args[0] for c in mock_lchown.call_args_list], [Path("/tmp/x")])

    @patch("os.lchown", side_effect=FileNotFoundError)
    def test_missing_paths_are_ignored(self, _lchown, _pw):
        deploy_lib.chown_paths_to_user([Path("/home/u/gone")], "u", Path("/home/u"))


class TestDeployOverlayOwnership(unittest.TestCase):
    def test_container_storage_is_untouched(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            home = tmp / "home"
            storage = home / ".local/share/containers/storage/rootfs/etc/sudo.conf"
            storage.parent.mkdir(parents=True)
            storage.touch()

            script_dir = tmp / "repo"
            overlay_home = script_dir / "dotfiles-overlay/home/new-user"
            (overlay_home / ".config/app").mkdir(parents=True)
            (overlay_home / ".config/app/app.conf").write_text("x")

            with patch.object(deploy_lib, "get_user_home", return_value=home), \
                    patch("pwd.getpwnam", return_value=FAKE_PW), \
                    patch("os.lchown") as mock_lchown, \
                    patch("subprocess.run") as mock_run:
                ok, err, _, _ = deploy_lib.deploy_overlay("u", script_dir)

            self.assertTrue(ok, err)
            chowned = {c.args[0] for c in mock_lchown.call_args_list}
            self.assertIn(home / ".config/app/app.conf", chowned)
            self.assertIn(home / ".config", chowned)
            self.assertFalse(any("containers" in str(p) for p in chowned))
            for call in mock_run.call_args_list:
                cmd = call.args[0]
                self.assertFalse(
                    cmd[:2] == ["chown", "-R"] and Path(cmd[-1]) == home,
                    f"recursive chown of home: {cmd}",
                )


if __name__ == "__main__":
    unittest.main()
