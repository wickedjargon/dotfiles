#!/usr/bin/env python3
"""
Command-line interface for dotfiles deployment.

Business logic lives in deploy_lib.py; this file is the sole entry point.
All inputs are provided via command-line arguments, making it suitable
for both interactive use and automation/LLM testing.

Usage:
    sudo python3 deploy.py --username myuser --password mypass
    sudo python3 deploy.py --username existinguser --yes
    sudo python3 deploy.py --username myuser --password mypass --yes --json
    sudo python3 deploy.py --username myuser --yes --with-archbox
    python3 deploy.py --username myuser --dry-run
"""

import argparse
import atexit
import json as json_mod
import re
import subprocess
import sys
import time
from pathlib import Path

# Import all business logic from deploy_lib.py
import deploy_lib


class CLIStdscr:
    """No-op stand-in for curses stdscr, needed because business logic
    calls reporter.stdscr.refresh() in several places."""

    def refresh(self):
        pass

    def getch(self):
        return ord("y")


class CLIReporter:
    """Reporter that prints deployment progress to stdout.

    Implements the same interface that deploy_lib.py business logic functions
    expect: show_progress(), show_message(), and stdscr.refresh().
    """

    def __init__(self, json_mode=False):
        self.stdscr = CLIStdscr()
        self._last_progress = None
        self._json_mode = json_mode
        # Accumulate structured events when in JSON mode
        self.events = []

    def show_progress(self, y, message, success=None):
        """Print a progress line with status indicator."""
        if self._json_mode:
            if success is not None:
                status = "ok" if success else "failed"
                self.events.append(
                    {"type": "progress", "message": message, "status": status}
                )
            return

        if success is True:
            status = "\033[32m[OK]\033[0m"
        elif success is False:
            status = "\033[31m[FAILED]\033[0m"
        else:
            status = "\033[33m[..]\033[0m"

        line = f"  {status} {message}"

        if self._last_progress == message and success is not None:
            sys.stdout.write(f"\033[A\033[2K{line}\n")
        else:
            print(line)

        sys.stdout.flush()
        self._last_progress = message

    def show_message(self, y, x, message, color_pair=0, bold=False):
        """Print a message to stdout. Row/column positioning is ignored."""
        # A non-progress message breaks the overwrite chain
        self._last_progress = None

        message = message.rstrip()
        if not message:
            return
        if "Press any key" in message:
            return

        if self._json_mode:
            self.events.append({"type": "message", "message": message})
            return

        print(f"  {message}")
        sys.stdout.flush()

    def draw_header(self, title):
        """Print a section header."""
        if self._json_mode:
            return
        width = 60
        print()
        print(f"  {title}")
        print()


def parse_args(argv=None):
    """Parse command-line arguments."""
    parser = argparse.ArgumentParser(
        description="Deploy dotfiles — command-line interface",
        epilog="Example: sudo python3 deploy.py --username myuser --password mypass --yes",
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )

    parser.add_argument(
        "--username",
        "-u",
        required=True,
        help="Username to create or deploy to",
    )
    parser.add_argument(
        "--password",
        "-p",
        default=None,
        help="Password for new user (not needed if user already exists)",
    )
    parser.add_argument(
        "--yes",
        "-y",
        action="store_true",
        default=False,
        help="Auto-confirm all prompts (required for non-interactive use)",
    )
    parser.add_argument(
        "--dry-run",
        "-n",
        action="store_true",
        default=False,
        help="Preview what would happen without making any changes",
    )
    parser.add_argument(
        "--with-archbox",
        action="store_true",
        default=False,
        help="Also create the archbox Arch Distrobox container and install its "
        "packages and Steam (slow; failures are reported but not fatal)",
    )
    parser.add_argument(
        "--json",
        action="store_true",
        default=False,
        help="Output results as JSON (for LLM/automation consumption)",
    )

    return parser.parse_args(argv)


def dry_run_preview(args, script_dir):
    """Show what the deployment would do without making any changes.
    Does not require root."""
    username = args.username
    json_mode = args.json

    steps = []

    # User creation
    if deploy_lib.user_exists(username):
        steps.append(
            {
                "step": "user",
                "action": "skip",
                "detail": f"User '{username}' already exists",
            }
        )
    else:
        steps.append(
            {
                "step": "user",
                "action": "create",
                "detail": f"Create user '{username}' with home directory",
            }
        )
        steps.append(
            {
                "step": "password",
                "action": "set",
                "detail": f"Set password for '{username}'",
            }
        )

    steps.append(
        {"step": "sudo", "action": "add", "detail": f"Add '{username}' to sudo group"}
    )
    steps.append(
        {"step": "video", "action": "add", "detail": f"Add '{username}' to video group (backlight control)"}
    )

    # Dotfile repos
    dotfiles_repos = deploy_lib.read_git_dotfiles_file(script_dir)
    if dotfiles_repos:
        for url, dest in dotfiles_repos:
            steps.append(
                {
                    "step": "clone_dotfile",
                    "action": "clone",
                    "detail": f"{url} → ~/{dest}",
                }
            )

    # Prerequisites
    steps.append(
        {"step": "prerequisites", "action": "install", "detail": "Install curl, gpg"}
    )

    # Third-party repos
    third_party_repos = deploy_lib.read_third_party_packages_file(script_dir)
    third_party_package_names = []
    if third_party_repos:
        for name, key_url, repo_line in third_party_repos:
            steps.append(
                {
                    "step": "third_party_repo",
                    "action": "setup",
                    "detail": f"Add repo for {name}",
                }
            )
            third_party_package_names.append(name)

    # Packages
    packages = deploy_lib.read_packages_file(script_dir)
    all_packages = packages + third_party_package_names
    already_installed = []
    to_install = []
    for pkg in all_packages:
        try:
            if deploy_lib.is_package_installed(pkg):
                already_installed.append(pkg)
            else:
                to_install.append(pkg)
        except FileNotFoundError:
            # dpkg-query not available (non-Debian host) — assume not installed
            to_install.append(pkg)

    if to_install:
        steps.append(
            {
                "step": "packages",
                "action": "install",
                "detail": f"{len(to_install)} packages to install",
                "packages": to_install,
            }
        )
    if already_installed:
        steps.append(
            {
                "step": "packages",
                "action": "skip",
                "detail": f"{len(already_installed)} packages already installed",
                "packages": already_installed,
            }
        )

    # Root deployment
    overlay_dir = script_dir / "dotfiles-overlay"
    if overlay_dir.exists():
        file_count = len(deploy_lib.overlay_source_files(overlay_dir))
        steps.append(
            {
                "step": "deploy_overlay",
                "action": "copy",
                "detail": f"Deploy {file_count} files from dotfiles-overlay/",
            }
        )

    # Fonts
    steps.append(
        {
            "step": "fonts",
            "action": "configure",
            "detail": "Rebuild font cache and enable fontconfig user config",
        }
    )

    # Source repos
    src_repos = deploy_lib.read_git_packages_src_file(script_dir)
    if src_repos:
        for url in src_repos:
            name = url.rstrip("/").split("/")[-1].replace(".git", "")
            steps.append(
                {
                    "step": "build_repo",
                    "action": "clone+build",
                    "detail": f"{name} ({url})",
                }
            )

    # pipx packages
    pipx_packages = deploy_lib.read_pipx_packages_file(script_dir)
    for pkg in pipx_packages:
        steps.append(
            {
                "step": "pipx_install",
                "action": "install",
                "detail": f"{pkg} (pipx, per-user)",
            }
        )

    # Rust toolchain (rustup itself comes from the apt list)
    steps.append(
        {
            "step": "rust_toolchain",
            "action": "install",
            "detail": "Rust stable toolchain (rustup default stable, per-user)"
            + "".join(f", {c}" for c in deploy_lib.read_rustup_components_file(script_dir)),
        }
    )

    # Rust books
    steps.append(
        {
            "step": "rust_books",
            "action": "install",
            "detail": "Rust books from rustup's docs into Emacs devdocs "
            "(rustbooks install rustup, per-user; the GitHub ones come with "
            "--with-archbox)",
        }
    )

    # Tor Browser
    if (script_dir / "scripts/install-debian-tor-browser.sh").exists():
        steps.append(
            {
                "step": "tor_browser",
                "action": "install",
                "detail": "Download and install Tor Browser",
            }
        )

    # Patches
    patches_dir = script_dir / "dotfiles-patches"
    if patches_dir.exists():
        patch_count = sum(1 for _ in patches_dir.rglob("*") if _.is_file())
        steps.append(
            {
                "step": "patches",
                "action": "apply",
                "detail": f"Apply {patch_count} patch files",
            }
        )

    # Services
    steps.append(
        {
            "step": "grub",
            "action": "configure",
            "detail": "Regenerate grub.cfg if GRUB's settings changed",
        }
    )
    steps.append(
        {
            "step": "keyd",
            "action": "configure",
            "detail": "Enable and restart keyd service",
        }
    )
    steps.append(
        {
            "step": "focus-console",
            "action": "configure",
            "detail": "Install kmscon from backports and enable it on "
            f"{deploy_lib.FOCUS_CONSOLE_TTY}",
        }
    )
    steps.append(
        {
            "step": "session-units",
            "action": "configure",
            "detail": "Start PipeWire and the SSH agent in the user's session, if one is running",
        }
    )
    steps.append(
        {
            "step": "timezone",
            "action": "configure",
            "detail": "Set the timezone from the machine's location (IP geolocation)",
        }
    )
    steps.append(
        {
            "step": "syncthing",
            "action": "configure",
            "detail": "Enable syncthing user service (starts at login)",
        }
    )

    # Firefox
    if (script_dir / "firefox/firefox-extensions.sh").exists():
        steps.append(
            {
                "step": "firefox_extensions",
                "action": "install",
                "detail": "Install Firefox extensions via policy",
            }
        )
    if (script_dir / "firefox/firefox-user.js").exists():
        steps.append(
            {
                "step": "firefox_userjs",
                "action": "install",
                "detail": "Deploy user.js to Firefox profiles",
            }
        )

    # archbox
    if getattr(args, "with_archbox", False):
        steps.append(
            {
                "step": "archbox",
                "action": "create",
                "detail": "Create archbox (Arch Distrobox), install Arch/AUR/npm "
                "packages and Steam as the user, then the Rust books from "
                "GitHub (rustbooks install github)",
            }
        )

    # Cleanup
    steps.append(
        {"step": "cleanup", "action": "run", "detail": "apt-get clean && autoremove"}
    )

    # Output
    if json_mode:
        result = {
            "dry_run": True,
            "username": username,
            "steps": steps,
            "total_steps": len(steps),
        }
        print(json_mod.dumps(result, indent=2))
    else:
        print()
        print("=" * 60)
        print("  DRY RUN — no changes will be made")
        print("=" * 60)
        print()
        print(f"  Target user: {username}")
        print(f"  Total steps: {len(steps)}")
        print()

        # Color map for action verbs
        action_colors = {
            "CREATE": "\033[32m",  # green
            "INSTALL": "\033[32m",  # green
            "SET": "\033[32m",  # green
            "ADD": "\033[32m",  # green
            "CLONE": "\033[36m",  # cyan
            "CLONE+BUILD": "\033[36m",  # cyan
            "COPY": "\033[36m",  # cyan
            "SETUP": "\033[36m",  # cyan
            "APPLY": "\033[36m",  # cyan
            "CONFIGURE": "\033[36m",  # cyan
            "RUN": "\033[36m",  # cyan
            "SKIP": "\033[33m",  # yellow
        }
        reset = "\033[0m"

        for i, step in enumerate(steps, 1):
            action = step["action"].upper()
            detail = step["detail"]
            color = action_colors.get(action, "")
            print(f"  {i:2d}. [{color}{action:>12s}{reset if color else ''}]  {detail}")
            if "packages" in step and step["action"] == "install":
                # Show first few packages
                pkgs = step["packages"]
                if len(pkgs) <= 10:
                    for pkg in pkgs:
                        print(f"                        - {pkg}")
                else:
                    for pkg in pkgs[:8]:
                        print(f"                        - {pkg}")
                    print(f"                        ... and {len(pkgs) - 8} more")

        print()
        print("  Run without --dry-run to execute.")
        print()


def handle_error(args, cli, message, is_fatal=False):
    """Handle an error: print, ask for confirmation or auto-continue.
    Returns True if should continue, False if should abort."""
    if cli._json_mode:
        cli.events.append({"type": "error", "message": message, "fatal": is_fatal})
    else:
        print(f"\033[31m  {message}\033[0m")

    if is_fatal:
        return False

    if args.yes:
        if not cli._json_mode:
            print("  --yes: continuing despite errors")
        return True
    else:
        response = input("  Continue anyway? [y/N]: ").strip().lower()
        return response == "y"


def print_problem_summary(json_result):
    """Repeat every error and warning at the end of the run, since the
    original messages have usually scrolled off the screen by then."""
    for title, items, color in (
        ("Errors", json_result.get("errors", []), "\033[31m"),
        ("Warnings", json_result.get("warnings", []), "\033[33m"),
    ):
        if not items:
            continue
        print(f"  {color}{title}:\033[0m")
        for item in items:
            print(f"  {color}  - {item}\033[0m")


def _json_exit(data, code=1):
    """Print a consistent JSON result and exit.

    Ensures every JSON output has the same top-level keys so that
    automation consumers only need to handle one schema."""
    out = {
        "success": data.get("success", False),
        "errors": data.get("errors", []),
        "warnings": data.get("warnings", []),
    }
    # Merge any extra keys from the caller (username, error, events, ...)
    for k, v in data.items():
        if k not in out:
            out[k] = v
    # Promote a single 'error' string into the errors list for consistency
    if "error" in out and out["error"] not in out["errors"]:
        out["errors"].insert(0, out.pop("error"))
    print(json_mod.dumps(out, indent=2))
    sys.stdout.flush()
    sys.exit(code)


def main(argv=None):
    """CLI entry point — orchestrates the full deployment pipeline."""
    args = parse_args(argv)
    cli = CLIReporter(json_mode=args.json)
    script_dir = Path(__file__).parent.resolve()
    had_errors = False
    start_time = time.monotonic()

    # JSON result accumulator
    json_result = {
        "success": True,
        "username": args.username,
        "errors": [],
        "warnings": [],
    }

    # ── Pre-flight checks ──────────────────────────────────────────

    # Validate username format (do this before root check so --dry-run works)
    if not re.match(r"^[a-z_][a-z0-9_-]*[$]?$", args.username):
        if args.json:
            _json_exit(
                {"success": False, "error": f"Invalid username '{args.username}'"}
            )
        else:
            print(f"\033[31mERROR: Invalid username '{args.username}'.\033[0m")
            print("Must start with lowercase letter or underscore.")
        sys.exit(1)

    # Dry-run mode — preview and exit (does not require root)
    if args.dry_run:
        dry_run_preview(args, script_dir)
        sys.exit(0)

    if not deploy_lib.check_root():
        if args.json:
            _json_exit({"success": False, "error": "Must be run as root (sudo)"})
        else:
            print("\033[31mERROR: This script must be run as root (sudo).\033[0m")
        sys.exit(1)

    username = args.username
    password = args.password

    # Logs are written as root; hand them to the user on every exit path.
    atexit.register(deploy_lib.give_logs_to_user, username)

    # ── User creation / verification ───────────────────────────────

    cli.draw_header("DOTFILES DEPLOYMENT")
    row = 4

    if deploy_lib.user_exists(username):
        if not args.json:
            print(f"  User '{username}' already exists. Continuing with deployment.")
        if not args.yes:
            response = input("  Continue? [y/N]: ").strip().lower()
            if response != "y":
                if not args.json:
                    print("Aborted.")
                sys.exit(0)
    else:
        if not password:
            if args.json:
                _json_exit(
                    {
                        "success": False,
                        "error": "--password is required when creating a new user",
                    }
                )
            else:
                print(
                    "\033[31mERROR: --password is required when creating a new user.\033[0m"
                )
            sys.exit(1)

        cli.show_progress(row, f"Creating user '{username}'...", success=None)
        success, error_msg = deploy_lib.create_user(username)
        if success:
            cli.show_progress(row, f"Creating user '{username}'...", success=True)
            row += 1

            cli.show_progress(row, "Setting password...", success=None)
            if deploy_lib.set_user_password(username, password):
                cli.show_progress(row, "Setting password...", success=True)
                row += 1
            else:
                cli.show_progress(row, "Setting password...", success=False)
                json_result["success"] = False
                json_result["errors"].append("Failed to set password")
                if args.json:
                    print(json_mod.dumps(json_result))
                sys.exit(1)
        else:
            cli.show_progress(row, f"Creating user '{username}'...", success=False)
            json_result["success"] = False
            json_result["errors"].append(f"Failed to create user: {error_msg}")
            if args.json:
                print(json_mod.dumps(json_result))
            elif error_msg:
                print(f"  Error: {error_msg}")
            sys.exit(1)

    # ── Add to sudo group ──────────────────────────────────────────

    cli.show_progress(row, "Adding to sudo group...", success=None)
    if deploy_lib.add_user_to_sudo(username):
        cli.show_progress(row, "Adding to sudo group...", success=True)
        row += 1
    else:
        cli.show_progress(row, "Adding to sudo group...", success=False)
        json_result["success"] = False
        json_result["errors"].append("Failed to add user to sudo group")
        if args.json:
            print(json_mod.dumps(json_result))
        sys.exit(1)

    # ── Add to video group (backlight control) ─────────────────────

    cli.show_progress(row, "Adding to video group...", success=None)
    if deploy_lib.add_user_to_video(username):
        cli.show_progress(row, "Adding to video group...", success=True)
        row += 1
    else:
        cli.show_progress(row, "Adding to video group...", success=False)
        json_result["errors"].append("Failed to add user to video group")
        if not handle_error(args, cli, "Failed to add user to video group"):
            json_result["success"] = False
            if args.json:
                print(json_mod.dumps(json_result))
            sys.exit(1)
        had_errors = True
        row += 3

    # ── Clone dotfile repos to home ────────────────────────────────

    dotfiles_repos = deploy_lib.read_git_dotfiles_file(script_dir)
    if dotfiles_repos:
        success, failed_repos, dotfiles_backup_dir, dotfiles_backed_up, row = (
            deploy_lib.clone_dotfiles_home(dotfiles_repos, username, cli, row)
        )

        if success:
            row += 1
            if dotfiles_backup_dir and dotfiles_backed_up:
                if not args.json:
                    print(f"  Backed up existing files to: {dotfiles_backup_dir.name}")
                row += 1
        else:
            row += 1
            err = f"Failed to clone: {', '.join(failed_repos)}"
            json_result["errors"].append(err)
            if not handle_error(args, cli, err):
                json_result["success"] = False
                if args.json:
                    print(json_mod.dumps(json_result))
                sys.exit(1)
            had_errors = True
            row += 3

    # ── Prerequisite packages (curl, gpg) ──────────────────────────

    cli.show_progress(row, "Checking prerequisite packages...", success=None)
    try:
        deploy_lib.apt_get(["install", "-y", "curl", "gpg"], check=True, timeout=300)
        cli.show_progress(row, "Checking prerequisite packages...", success=True)
        row += 1
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired):
        cli.show_progress(row, "Checking prerequisite packages...", success=False)
        json_result["warnings"].append(
            "Failed to install curl/gpg. Third-party repos may fail."
        )
        if not args.json:
            print("  Failed to install curl/gpg. Third-party repos may fail.")
        row += 2

    # ── Setup third-party repositories ─────────────────────────────

    third_party_repos = deploy_lib.read_third_party_packages_file(script_dir)
    third_party_package_names = []
    if third_party_repos:
        success, result, row = deploy_lib.setup_third_party_repos(
            third_party_repos, cli, row
        )

        if success:
            third_party_package_names = [name for name, _, _ in third_party_repos]
            row += 1
        else:
            failed_repos = result
            row += 1
            err = f"Failed to setup repos: {', '.join(failed_repos)}"
            json_result["errors"].append(err)
            if not handle_error(args, cli, err):
                json_result["success"] = False
                if args.json:
                    print(json_mod.dumps(json_result))
                sys.exit(1)
            had_errors = True
            row += 3

    # ── Install packages ───────────────────────────────────────────

    packages = deploy_lib.read_packages_file(script_dir)
    all_packages = packages + third_party_package_names
    if all_packages:
        success, result, row = deploy_lib.install_packages(all_packages, cli, row)

        if success:
            row += 1
        else:
            failed_packages = result
            row += 1
            err = f"Failed to install: {', '.join(failed_packages)}"
            json_result["errors"].append(err)
            if not handle_error(args, cli, err):
                json_result["success"] = False
                if args.json:
                    print(json_mod.dumps(json_result))
                sys.exit(1)
            had_errors = True
            row += 3

    # ── Deploy dotfiles-overlay/ files ──────────────────────────────

    cli.show_progress(row, "Deploying from dotfiles-overlay/...", success=None)

    success, error, backup_dir, backed_up_items = deploy_lib.deploy_overlay(
        username, script_dir
    )

    if not success:
        cli.show_progress(row, "Deploying from dotfiles-overlay/...", success=False)
        err = f"Failed to deploy from dotfiles-overlay/: {error}"
        json_result["success"] = False
        json_result["errors"].append(err)
        if args.json:
            print(json_mod.dumps(json_result))
        else:
            print(f"\033[31m  Error: {error}\033[0m")
        sys.exit(1)
    else:
        cli.show_progress(row, "Deploying from dotfiles-overlay/...", success=True)
        row += 2
        if backup_dir and backed_up_items:
            if not args.json:
                print(f"  Backed up existing files to: {backup_dir.name}")
            row += 1

    # ── Configure fonts ────────────────────────────────────────────

    success, error = deploy_lib.configure_fonts()
    if not success:
        json_result["warnings"].append(f"fonts: {error}")
        if not args.json:
            print(f"\033[33m  Warning: {error}\033[0m")
        row += 1

    # ── Clone and build source repos ───────────────────────────────

    src_repos = deploy_lib.read_git_packages_src_file(script_dir)
    if src_repos:
        success, failed_repos, row = deploy_lib.clone_and_build_repos(
            src_repos, username, cli, row
        )

        if success:
            row += 1
        else:
            row += 1
            err = f"Failed to build: {', '.join(failed_repos)}"
            json_result["errors"].append(err)
            if not handle_error(args, cli, err):
                json_result["success"] = False
                if args.json:
                    print(json_mod.dumps(json_result))
                sys.exit(1)
            had_errors = True
            row += 3

    # ── Install pipx packages (per-user) ───────────────────────────

    pipx_packages = deploy_lib.read_pipx_packages_file(script_dir)
    if pipx_packages:
        success, failed_pipx, row = deploy_lib.install_pipx_packages(
            pipx_packages, username, cli, row
        )

        if success:
            row += 1
        else:
            row += 1
            err = f"Failed to install pipx packages: {', '.join(failed_pipx)}"
            json_result["errors"].append(err)
            if not handle_error(args, cli, err):
                json_result["success"] = False
                if args.json:
                    print(json_mod.dumps(json_result))
                sys.exit(1)
            had_errors = True
            row += 3

    # ── Install Rust toolchain (per-user) ──────────────────────────

    success, error, row = deploy_lib.install_rust_toolchain(
        username, cli, row, deploy_lib.read_rustup_components_file(script_dir))
    if not success:
        error_last_line = error.strip().splitlines()[-1] if error else "Unknown"
        err = f"Rust toolchain installation failed: {error_last_line}"
        json_result["errors"].append(err)
        if not handle_error(args, cli, err):
            json_result["success"] = False
            if args.json:
                print(json_mod.dumps(json_result))
            sys.exit(1)
        had_errors = True
        row += 3

    # ── Install Rust books (per-user, non-fatal) ───────────────────

    success, error, row = deploy_lib.install_rust_books(username, cli, row)
    if not success:
        error_last_line = error.strip().splitlines()[-1] if error else "Unknown"
        json_result["warnings"].append(f"Rust books: {error_last_line}")
        if not args.json:
            print(f"\033[33m  Warning: Rust books: {error_last_line}\033[0m")
            print("  Rerun later with: rustbooks install all")
        row += 2

    # ── Install Tor Browser ────────────────────────────────────────

    success, error, row = deploy_lib.install_tor_browser(username, script_dir, cli, row)
    if not success:
        error_last_line = error.strip().splitlines()[-1] if error else "Unknown"
        err = f"Tor Browser installation failed: {error_last_line}"
        json_result["errors"].append(err)
        if not handle_error(args, cli, err):
            json_result["success"] = False
            if args.json:
                print(json_mod.dumps(json_result))
            sys.exit(1)
        had_errors = True
        row += 3

    # ── Install Claude Code ────────────────────────────────────────

    success, error, row = deploy_lib.install_claude_code(username, script_dir, cli, row)
    if not success:
        error_last_line = error.strip().splitlines()[-1] if error else "Unknown"
        err = f"Claude Code installation failed: {error_last_line}"
        json_result["errors"].append(err)
        if not handle_error(args, cli, err):
            json_result["success"] = False
            if args.json:
                print(json_mod.dumps(json_result))
            sys.exit(1)
        had_errors = True
        row += 3

    # ── Apply system patches ───────────────────────────────────────

    cli.show_progress(row, "Applying system patches...", success=None)

    success, error = deploy_lib.deploy_patches_to_system(script_dir)

    if not success:
        cli.show_progress(row, "Applying system patches...", success=False)
        err = f"Failed to apply patches: {error}"
        json_result["errors"].append(err)
        if not handle_error(args, cli, err):
            json_result["success"] = False
            if args.json:
                print(json_mod.dumps(json_result))
            sys.exit(1)
        had_errors = True
        row += 4
    else:
        cli.show_progress(row, "Applying system patches...", success=True)
        row += 1

    # ── Regenerate grub.cfg ────────────────────────────────────────

    success, error = deploy_lib.configure_grub()
    if not success:
        json_result["warnings"].append(f"grub: {error}")
        if not args.json:
            print(f"\033[33m  Warning: {error}\033[0m")
        row += 1

    # ── Configure keyd ─────────────────────────────────────────────

    success, error = deploy_lib.configure_keyd()
    if not success:
        json_result["warnings"].append(f"keyd: {error}")
        if not args.json:
            print(f"\033[33m  Warning: {error}\033[0m")
        row += 1

    # ── Focus console: kmscon on one virtual terminal ──────────────

    success, error = deploy_lib.configure_focus_console()
    if not success:
        json_result["warnings"].append(f"focus console: {error}")
        if not args.json:
            print(f"\033[33m  Warning: {error}\033[0m")
        row += 1

    # ── Start audio and the SSH agent in a running session ─────────

    success, error = deploy_lib.start_session_units(username)
    if not success:
        json_result["warnings"].append(f"session units: {error}")
        if not args.json:
            print(f"\033[33m  Warning: {error}\033[0m")
        row += 1

    # ── Timezone from the machine's location ───────────────────────

    cli.show_progress(row, "Detecting timezone...", success=None)
    zone = deploy_lib.detect_timezone()
    cli.show_progress(row, "Detecting timezone...", success=True)
    row += 1
    if zone and not args.json:
        print(f"  Timezone: {zone}")
        row += 1

    # ── Enable syncthing (user service) ────────────────────────────

    success, error = deploy_lib.configure_syncthing(username)
    if not success:
        json_result["warnings"].append(f"syncthing: {error}")
        if not args.json:
            print(f"\033[33m  Warning: {error}\033[0m")
        row += 1


    # ── Install Firefox extensions ─────────────────────────────────

    cli.show_progress(row, "Installing Firefox extensions...", success=None)

    success, error = deploy_lib.install_firefox_extensions(script_dir)

    if not success:
        cli.show_progress(row, "Installing Firefox extensions...", success=False)
        err = f"Failed to install Firefox extensions: {error}"
        json_result["errors"].append(err)
        if not handle_error(args, cli, err):
            json_result["success"] = False
            if args.json:
                print(json_mod.dumps(json_result))
            sys.exit(1)
        had_errors = True
        row += 4
    else:
        cli.show_progress(row, "Installing Firefox extensions...", success=True)
        row += 1

    # ── Install Firefox user.js ────────────────────────────────────

    success, error, row = deploy_lib.install_firefox_userjs(username, script_dir, cli, row)
    if not success:
        error_last_line = error.strip().splitlines()[-1] if error else "Unknown"
        err = f"Failed to install Firefox user.js: {error_last_line}"
        json_result["errors"].append(err)
        if not handle_error(args, cli, err):
            json_result["success"] = False
            if args.json:
                print(json_mod.dumps(json_result))
            sys.exit(1)
        had_errors = True
        row += 3

    # ── archbox (optional, non-fatal) ──────────────────────────────

    if args.with_archbox:
        success, error, row = deploy_lib.setup_archbox(username, script_dir, cli, row)
        if not success:
            err = f"archbox: {error}"
            json_result["errors"].append(err)
            if not args.json:
                print(f"\033[31m  {err}\033[0m")
                print("  Rerun later with: ~/d/projects/dotfiles/scripts/create-archbox.sh")
            had_errors = True
            row += 2

    # ── Cleanup ────────────────────────────────────────────────────

    cli.show_progress(row, "Cleaning up...", success=None)

    try:
        deploy_lib.apt_get(["clean"], check=True, timeout=120)
        deploy_lib.apt_get(["autoremove", "-y"], check=True, timeout=600)
        cli.show_progress(row, "Cleaning up...", success=True)
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        deploy_lib.log_error("Cleanup failed", e)
        cli.show_progress(row, "Cleaning up...", success=False)
    row += 1

    # ── Done ───────────────────────────────────────────────────────

    if had_errors:
        json_result["success"] = True  # partial success — we continued
        json_result["partial"] = True

    elapsed = time.monotonic() - start_time
    elapsed_str = f"{int(elapsed // 60)}m {int(elapsed % 60)}s"

    if args.json:
        json_result["events"] = cli.events
        json_result["elapsed_seconds"] = round(elapsed, 1)
        print(json_mod.dumps(json_result, indent=2))
    else:
        print()
        if had_errors:
            print(
                f"\033[33m  Deployment complete (with some errors) in {elapsed_str}.\033[0m"
            )
        else:
            print(f"\033[32m  Deployment complete in {elapsed_str}!\033[0m")
        print_problem_summary(json_result)
        if had_errors:
            print(f"  Check {deploy_lib.LOG_FILE} for details.")

    sys.exit(0)


if __name__ == "__main__":
    main()
