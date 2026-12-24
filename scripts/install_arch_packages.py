#!/usr/bin/env python3
"""
install_arch_packages.py

Installs official (pacman) and AUR packages on an Arch Linux system.
- Reads package lists from packages/arch-pacman-packages.txt and
  packages/arch-aur-packages.txt relative to the repo root.
- Enables the [multilib] repo (steam and its lib32-* deps live there).
- Bootstraps yay from source if not already installed.
- Skips packages that are already installed.
- Installs pacman packages in one batch, falling back to one at a time if the
  batch fails, so failures name exact packages.
- Prints one "[[progress]] Installing ... Package i/N: name" line per listed
  package; deploy.py --with-archbox shows those on screen.
- Installs pacman hooks (scripts/archbox/) that add GUI apps to the host
  app launcher on install and remove them on uninstall, then adds the ones
  already installed.
- Puts the commands listed in ~/.config/archbox/host-commands on the host's
  PATH (scripts/archbox/archbox-host-commands).
- Reports any packages that failed to install.

Must be run as a normal user (not root).
"""

import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent
PACMAN_PACKAGES_FILE = REPO_ROOT / "packages" / "arch-pacman-packages.txt"
AUR_PACKAGES_FILE = REPO_ROOT / "packages" / "arch-aur-packages.txt"
NPM_PACKAGES_FILE = REPO_ROOT / "packages" / "arch-npm-packages.txt"
LAUNCHER_DIR = REPO_ROOT / "scripts" / "archbox"
LAUNCHER_SYNC = "archbox-launcher-sync"
LAUNCHER_HOOKS = ("archbox-launcher-add.hook", "archbox-launcher-remove.hook")
HOST_COMMANDS = LAUNCHER_DIR / "archbox-host-commands"

YAY_GIT_URL = "https://aur.archlinux.org/yay.git"
PACMAN_CONF = Path("/etc/pacman.conf")
MULTILIB_BLOCK = "\n[multilib]\nInclude = /etc/pacman.d/mirrorlist\n"

# Keep in sync with deploy_lib.PROGRESS_MARK.
PROGRESS_MARK = "[[progress]] "

# pacman prints one of these per package when progress bars are off.
PACMAN_OP = re.compile(r"^(?:installing|upgrading|reinstalling|downgrading) (\S+)\.\.\.$")


class Progress:
    """Prints "Installing <kind> Package i/N: name" lines for deploy.py."""

    def __init__(self, kind: str, total: int):
        self.kind, self.total, self.count = kind, total, 0

    def show(self, package: str) -> None:
        self.count += 1
        print(f"{PROGRESS_MARK}Installing {self.kind} Package "
              f"{self.count}/{self.total}: {package}", flush=True)


def read_package_list(filepath: Path) -> list[str]:
    """Read a package list file, returning non-empty, non-comment lines."""
    if not filepath.exists():
        print(f"ERROR: Package list not found: {filepath}", file=sys.stderr)
        sys.exit(1)
    with open(filepath) as f:
        packages = []
        for line in f:
            stripped = line.strip()
            if stripped and not stripped.startswith("#"):
                packages.append(stripped)
    return packages


def multilib_enabled_text(text: str) -> str | None:
    """Return pacman.conf text with [multilib] enabled, or None if it already is.

    Uncomments the stock "#[multilib]" header and the "#Include" line after
    it; appends a [multilib] block if the header isn't there at all.
    """
    lines = text.splitlines(keepends=True)
    if any(line.strip() == "[multilib]" for line in lines):
        return None
    for i, line in enumerate(lines):
        if line.strip() == "#[multilib]":
            lines[i] = line.replace("#", "", 1)
            for j in range(i + 1, len(lines)):
                if lines[j].lstrip().startswith("#Include"):
                    lines[j] = lines[j].replace("#", "", 1)
                    break
                if lines[j].strip() and not lines[j].lstrip().startswith("#"):
                    break
            return "".join(lines)
    return text.rstrip("\n") + "\n" + MULTILIB_BLOCK


def enable_multilib() -> bool:
    """Enable [multilib] in /etc/pacman.conf and sync. Returns True on success."""
    new_text = multilib_enabled_text(PACMAN_CONF.read_text())
    if new_text is None:
        print("[multilib] is already enabled.")
        return True

    print("Enabling the [multilib] repository...")
    write = subprocess.run(
        ["sudo", "tee", str(PACMAN_CONF)],
        input=new_text, text=True, stdout=subprocess.DEVNULL,
    )
    if write.returncode != 0:
        print("ERROR: Failed to write /etc/pacman.conf.", file=sys.stderr)
        return False
    return subprocess.run(["sudo", "pacman", "-Sy", "--noconfirm"]).returncode == 0


def is_installed(package: str) -> bool:
    """Check if a package is already installed via pacman."""
    result = subprocess.run(
        ["pacman", "-Q", package],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return result.returncode == 0


def run_pacman_batch(packages: list[str], on_installed) -> int:
    """Install packages in one pacman call, echoing its output and calling
    on_installed(name) as pacman reports each one. Returns the exit code."""
    proc = subprocess.Popen(
        ["sudo", "pacman", "-S", "--noconfirm", "--needed", "--noprogressbar",
         *packages],
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
        errors="replace",
    )
    for line in proc.stdout:
        sys.stdout.write(line)
        m = PACMAN_OP.match(line.strip())
        if m:
            on_installed(m.group(1))
    sys.stdout.flush()
    return proc.wait()


def install_pacman_packages(packages: list[str]) -> list[str]:
    """Install official repo packages via sudo pacman. Returns failed packages.

    One batch first (faster than a pacman run per package). If it fails, e.g.
    because one name no longer exists, pacman installs nothing, so retry one
    at a time and report exactly which packages failed.
    """
    progress = Progress("pacman", len(packages))
    to_install = [p for p in packages if not is_installed(p)]
    for p in packages:
        if p not in to_install:
            progress.show(p)

    if not to_install:
        print("All pacman packages are already installed.")
        return []

    print(f"\nInstalling {len(to_install)} pacman package(s):")
    for p in to_install:
        print(f"  - {p}")

    pending = set(to_install)

    def on_installed(name: str) -> None:
        if name in pending:
            pending.discard(name)
            progress.show(name)

    if run_pacman_batch(to_install, on_installed) == 0:
        for p in to_install:  # names pacman didn't print as-is (groups etc.)
            if p in pending:
                pending.discard(p)
                progress.show(p)
        return [p for p in to_install if not is_installed(p)]

    print("\nBatch pacman install failed; installing one at a time.")
    failed = []
    for p in to_install:
        if p not in pending:
            continue  # installed during the batch, already shown
        pending.discard(p)
        progress.show(p)
        if is_installed(p):
            continue
        result = subprocess.run(["sudo", "pacman", "-S", "--noconfirm", "--needed", p])
        if result.returncode != 0 or not is_installed(p):
            failed.append(p)
    return failed


def install_yay() -> bool:
    """Bootstrap yay from source via git clone + makepkg. Returns True on success."""
    if is_installed("yay"):
        print("yay is already installed.")
        return True

    print("\nBootstrapping yay from source...")
    with tempfile.TemporaryDirectory(prefix="yay-build-") as tmpdir:
        yay_dir = os.path.join(tmpdir, "yay")
        clone_result = subprocess.run(
            ["git", "clone", YAY_GIT_URL, yay_dir],
        )
        if clone_result.returncode != 0:
            print("ERROR: Failed to clone yay repository.", file=sys.stderr)
            return False

        build_result = subprocess.run(
            ["makepkg", "-si", "--noconfirm"],
            cwd=yay_dir,
        )
        if build_result.returncode != 0:
            print("ERROR: Failed to build/install yay.", file=sys.stderr)
            return False

    print("yay installed successfully.")
    return True


def install_aur_packages(packages: list[str]) -> list[str]:
    """Install AUR packages via yay. Returns failed packages."""
    progress = Progress("AUR", len(packages))
    to_install = [p for p in packages if not is_installed(p)]
    for p in packages:
        if p not in to_install:
            progress.show(p)

    if not to_install:
        print("All AUR packages are already installed.")
        return []

    print(f"\nInstalling {len(to_install)} AUR package(s):")
    for p in to_install:
        print(f"  - {p}")

    failed = []
    for pkg in to_install:
        progress.show(pkg)
        result = subprocess.run(
            ["yay", "-S", "--noconfirm", "--needed", pkg]
        )
        if result.returncode != 0 or not is_installed(pkg):
            failed.append(pkg)

    return failed


def is_npm_installed(package: str) -> bool:
    """Check if an npm package is already installed globally."""
    result = subprocess.run(
        ["npm", "ls", "-g", "--depth=0", package],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return result.returncode == 0


def install_npm_packages(packages: list[str]) -> list[str]:
    """Install global npm packages. Returns failed packages.

    Globals land in ~/.npm-global via the prefix in ~/.npmrc, so no sudo is
    needed and the home-shared install is visible outside the container.
    """
    progress = Progress("npm", len(packages))
    to_install = [p for p in packages if not is_npm_installed(p)]
    for p in packages:
        if p not in to_install:
            progress.show(p)

    if not to_install:
        print("All npm packages are already installed.")
        return []

    print(f"\nInstalling {len(to_install)} npm package(s):")
    for p in to_install:
        print(f"  - {p}")

    failed = []
    for pkg in to_install:
        progress.show(pkg)
        result = subprocess.run(["npm", "install", "-g", pkg])
        if result.returncode != 0 or not is_npm_installed(pkg):
            failed.append(pkg)

    return failed


def install_launcher_hooks() -> bool:
    """Install archbox-launcher-sync and its pacman hooks. Returns success."""
    print("Installing the app-launcher hooks...")
    copies = [(LAUNCHER_DIR / LAUNCHER_SYNC, f"/usr/local/bin/{LAUNCHER_SYNC}", "755")]
    copies += [(LAUNCHER_DIR / h, f"/etc/pacman.d/hooks/{h}", "644")
               for h in LAUNCHER_HOOKS]
    for src, dest, mode in copies:
        if subprocess.run(["sudo", "install", "-D", "-m", mode, str(src), dest]).returncode:
            return False
    return True


def sync_launcher() -> None:
    """Add launcher entries for GUI apps installed before the hooks were."""
    subprocess.run(["sudo", f"/usr/local/bin/{LAUNCHER_SYNC}", "--all"])


def export_host_commands() -> None:
    """Put the listed archbox commands on the host's PATH."""
    print("\nExporting commands to the host...")
    if subprocess.run([sys.executable, str(HOST_COMMANDS)]).returncode:
        print("WARNING: some commands were not exported to the host.",
              file=sys.stderr)


def main():
    # Refuse to run as root
    if os.geteuid() == 0:
        print("ERROR: Do not run this script as root.", file=sys.stderr)
        print("Run as a normal user; sudo will be invoked where needed.", file=sys.stderr)
        sys.exit(1)

    print("=== Arch Package Installer ===\n")

    # --- Pacman packages ---
    print(f"Reading pacman packages from: {PACMAN_PACKAGES_FILE}")
    pacman_packages = read_package_list(PACMAN_PACKAGES_FILE)
    print(f"Found {len(pacman_packages)} package(s) in list.")

    if not enable_multilib():
        print("WARNING: [multilib] not enabled; steam will fail to install.",
              file=sys.stderr)

    # Before any install, so every GUI app installed below gets a launcher entry.
    hooks_ok = install_launcher_hooks()
    if not hooks_ok:
        print("WARNING: app-launcher hooks not installed.", file=sys.stderr)

    pacman_failed = install_pacman_packages(pacman_packages)

    # --- yay ---
    yay_ok = install_yay()

    # --- AUR packages ---
    aur_failed: list[str] = []
    if yay_ok:
        print(f"\nReading AUR packages from: {AUR_PACKAGES_FILE}")
        aur_packages = read_package_list(AUR_PACKAGES_FILE)
        print(f"Found {len(aur_packages)} package(s) in list.")

        aur_failed = install_aur_packages(aur_packages)
    else:
        print("\nSkipping AUR packages because yay is not available.")
        aur_failed = ["(all AUR packages skipped — yay not installed)"]

    # --- npm packages ---
    print(f"\nReading npm packages from: {NPM_PACKAGES_FILE}")
    npm_packages = read_package_list(NPM_PACKAGES_FILE)
    print(f"Found {len(npm_packages)} package(s) in list.")

    npm_failed = install_npm_packages(npm_packages)

    if hooks_ok:
        sync_launcher()
    export_host_commands()

    # --- Report ---
    all_failed = pacman_failed + aur_failed + npm_failed
    print("\n" + "=" * 40)
    if all_failed:
        print("The following packages FAILED to install:")
        for p in all_failed:
            print(f"  ✗ {p}")
        sys.exit(1)
    else:
        print("All packages installed successfully. ✓")


if __name__ == "__main__":
    main()
