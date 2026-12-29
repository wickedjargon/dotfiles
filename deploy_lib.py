#!/usr/bin/env python3
"""
Business-logic library for dotfiles deployment.

Provides helper functions for user creation, package installation,
dotfile overlay deployment, patching, and service configuration.

This module is imported by deploy.py, which is the sole entry point.
"""

import collections
import datetime
import os
import pwd
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time
import traceback
from pathlib import Path


def run_command_with_retry(cmd, max_retries=3, delay=2, **kwargs):
    """Run subprocess.run with retries.

    Retries on both non-zero exit (CalledProcessError) and timeouts, since a
    slow network — the usual reason a key/download fetch fails — manifests as a
    TimeoutExpired, not a failed exit code.
    """
    for attempt in range(max_retries):
        try:
            return subprocess.run(cmd, **kwargs)
        except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
            if attempt == max_retries - 1:
                raise  # Re-raise on last attempt

            # Log retry attempt
            log_error(f"Command failed (attempt {attempt + 1}/{max_retries}): {cmd}", e)
            time.sleep(delay)
    return None  # Should not be reached due to raise


def _apt_get_cmd(args):
    """Build a non-interactive `apt-get <args>` command and its environment."""
    env = dict(os.environ, DEBIAN_FRONTEND="noninteractive")
    cmd = ["apt-get", args[0]]
    # Conffile policy only matters for commands that unpack packages.
    if args[0] in ("install", "upgrade", "dist-upgrade", "full-upgrade"):
        cmd += [
            # No pty for dpkg: with one, apt puts the terminal it finds on
            # stdin into raw mode while dpkg runs, and every line this
            # script prints meanwhile starts where the last one ended
            # (a staircase across the screen). See also APT_STDIN.
            "-o",
            "Dpkg::Use-Pty=0",
            "-o",
            "Dpkg::Options::=--force-confold",
            "-o",
            "Dpkg::Options::=--force-confdef",
        ]
    cmd += list(args[1:])
    return cmd, env


# apt and dpkg never get the terminal as stdin: nothing here is interactive,
# and they change its settings while they run (see _apt_get_cmd).
APT_STDIN = subprocess.DEVNULL


def apt_get(args, check=True, timeout=1800, quiet=True):
    """Run `apt-get <args>` non-interactively.

    Forces DEBIAN_FRONTEND=noninteractive plus conffile-handling options so a
    fresh-machine run can never block on a dpkg/debconf prompt (which `-y`
    alone does not answer), and always applies a timeout so a wedged apt can't
    hang the deploy forever. Returns the CompletedProcess.
    """
    cmd, env = _apt_get_cmd(args)
    stream = subprocess.DEVNULL if quiet else None
    return subprocess.run(
        cmd, check=check, env=env, timeout=timeout, stdout=stream, stderr=stream,
        stdin=APT_STDIN,
    )


def run_streaming(cmd, on_line, timeout, env=None, cwd=None, stdin=None):
    """Run cmd, calling on_line(line) for each line of stdout+stderr as it
    arrives.

    Raises CalledProcessError on a non-zero exit and TimeoutExpired if it runs
    longer than timeout seconds (the process is killed). Both carry the last
    200 output lines in .output, for log_error.
    """
    proc = subprocess.Popen(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        errors="replace",
        env=env,
        cwd=cwd,
        stdin=stdin,
    )
    timed_out = threading.Event()

    def kill():
        timed_out.set()
        proc.kill()

    timer = threading.Timer(timeout, kill)
    timer.start()
    tail = collections.deque(maxlen=200)
    try:
        for line in proc.stdout:
            tail.append(line)
            on_line(line)
        proc.wait()
    finally:
        timer.cancel()
        proc.stdout.close()
    if timed_out.is_set():
        raise subprocess.TimeoutExpired(cmd, timeout, output="".join(tail))
    if proc.returncode != 0:
        raise subprocess.CalledProcessError(
            proc.returncode, cmd, output="".join(tail)
        )


# apt prints this once per package it finishes installing.
APT_SETTING_UP = re.compile(r"^Setting up ([^\s:]+)(?::\S+)? \(")


def apt_install_batch(packages, on_installed, timeout=3600):
    """Install all packages in one apt-get call (triggers run once instead of
    once per package). Calls on_installed(name) as apt sets up each one,
    dependencies included. Raises like run_streaming."""
    cmd, env = _apt_get_cmd(["install", "-y", *packages])

    def on_line(line):
        m = APT_SETTING_UP.match(line)
        if m:
            on_installed(m.group(1))

    run_streaming(cmd, on_line, timeout, env=env, stdin=APT_STDIN)


def get_user_home(username):
    """Return the user's real home directory.

    Reads it from the passwd database rather than assuming /home/<username>,
    which is wrong for system users or any account created with a non-default
    home. Falls back to /home/<username> if the user isn't in passwd yet.
    """
    try:
        return Path(pwd.getpwnam(username).pw_dir)
    except KeyError:
        return Path(f"/home/{username}")


def chown_paths_to_user(paths, username, home_dir):
    """Give the user ownership of each path and of its parent directories up
    to and including home_dir.

    Deliberately NOT recursive over home: a `chown -R` of home rewrites
    files that must keep other owners, e.g. rootless podman storage under
    ~/.local/share/containers (archbox), whose files belong to subordinate
    uids. That broke sudo inside archbox on every deploy rerun.
    """
    try:
        pw = pwd.getpwnam(username)
    except KeyError as e:
        log_error(f"chown: unknown user {username}", e)
        return
    home_dir = Path(home_dir)
    targets = set()
    for path in paths:
        path = Path(path)
        targets.add(path)
        if path != home_dir and home_dir not in path.parents:
            continue
        for parent in path.parents:
            targets.add(parent)
            if parent == home_dir:
                break
    for target in sorted(targets):
        try:
            os.lchown(target, pw.pw_uid, pw.pw_gid)
        except FileNotFoundError:
            pass
        except OSError as e:
            log_error(f"Failed to chown {target}", e)


def get_log_file_path():
    """Create a timestamped log file path for this run.

    Each invocation gets its own file, e.g.
    /tmp/dotfiles-deploy-2026-02-24_214718.log
    Lexicographic ordering == chronological ordering.
    """
    stamp = datetime.datetime.now().strftime("%Y-%m-%d_%H%M%S")
    return f"/tmp/dotfiles-deploy-{stamp}.log"


LOG_FILE = get_log_file_path()


def log_error(message, exception=None, context=None):
    """Log error to secure temporary file"""

    try:
        # Create or append to log file
        with open(LOG_FILE, "a") as f:
            # Ensure secure permissions (only owner can read/write)
            try:
                os.chmod(LOG_FILE, 0o600)
            except OSError:
                pass  # Best effort

            timestamp = datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S")
            f.write(f"\n{'-'*60}\n")
            f.write(f"[{timestamp}] ERROR: {message}\n")

            if context:
                f.write(f"Context: {context}\n")

            if isinstance(exception, subprocess.CalledProcessError):
                # Clean logging for subprocess errors - NO TRACEBACK
                f.write(f"Command: {exception.cmd}\n")
                f.write(f"Return Code: {exception.returncode}\n")
                if exception.stdout:
                    f.write(f"STDOUT:\n{exception.stdout}\n")
                if exception.stderr:
                    f.write(f"STDERR:\n{exception.stderr}\n")
            elif exception:
                # Standard logging for other exceptions
                f.write(f"Exception Type: {type(exception).__name__}\n")
                f.write(f"Exception Message: {str(exception)}\n")

                # Write traceback for unexpected python exceptions
                f.write("\nTraceback:\n")
                traceback.print_tb(exception.__traceback__, file=f)

            f.write(f"{'-'*60}\n")
    except Exception:
        # Failsafe: if logging fails, try to print to stderr (though curses might hide it)
        # but don't crash the program
        pass





def check_root():
    """Check if script is running as root"""
    return os.geteuid() == 0


def user_exists(username):
    """Check if user already exists"""
    try:
        subprocess.run(["id", username], capture_output=True, check=True)
        return True
    except subprocess.CalledProcessError:
        return False


def create_user(username):
    """Create a new user with home directory"""
    try:
        # Create user with home directory
        subprocess.run(
            [
                "useradd",
                "-m",  # Create home directory
                "-s",
                "/bin/bash",  # Set default shell
                username,
            ],
            check=True,
            capture_output=True,
        )
        return True, None
    except subprocess.CalledProcessError as e:
        error_msg = e.stderr.decode() if e.stderr else str(e)
        log_error(f"Failed to create user '{username}'", e)
        return False, error_msg


def set_user_password(username, password):
    """Set password for user using chpasswd"""
    try:
        # Use chpasswd to set password
        process = subprocess.Popen(["chpasswd"], stdin=subprocess.PIPE)
        process.communicate(f"{username}:{password}".encode())
        return process.returncode == 0
    except Exception as e:
        log_error(f"Failed to set password for user '{username}'", e)
        return False


def add_user_to_sudo(username):
    """Add user to sudo group"""
    try:
        subprocess.run(
            ["usermod", "-aG", "sudo", username], check=True, capture_output=True
        )
        return True
    except subprocess.CalledProcessError as e:
        log_error(f"Failed to add user '{username}' to sudo group", e)
        return False


def add_user_to_video(username):
    """Add user to video group for backlight control (brightnessctl)"""
    try:
        subprocess.run(
            ["usermod", "-aG", "video", username], check=True, capture_output=True
        )
        return True
    except subprocess.CalledProcessError as e:
        log_error(f"Failed to add user '{username}' to video group", e)
        return False


def is_valid_git_url(url):
    """Validate that a URL is a safe git repository URL"""
    # Allow https://, git://, and git@ SSH URLs
    valid_patterns = [
        r"^https://[a-zA-Z0-9][-a-zA-Z0-9.]*[a-zA-Z0-9](/[-a-zA-Z0-9._]+)+(\.git)?$",
        r"^git://[a-zA-Z0-9][-a-zA-Z0-9.]*[a-zA-Z0-9](/[-a-zA-Z0-9._]+)+(\.git)?$",
        r"^git@[a-zA-Z0-9][-a-zA-Z0-9.]*[a-zA-Z0-9]:[-a-zA-Z0-9._/]+(\.git)?$",
    ]
    return any(re.match(pattern, url) for pattern in valid_patterns)


def read_git_packages_src_file(script_dir):
    """Read git repository URLs from git-packages-src file"""
    packages_file = script_dir / "packages/debian-git-packages-src.txt"
    if not packages_file.exists():
        return []

    repos = []
    with open(packages_file, "r") as f:
        for line_num, line in enumerate(f, 1):
            line = line.strip()
            # Skip empty lines and full-line comments
            if not line or line.startswith("#"):
                continue

            # Handle inline comments
            if "#" in line:
                line = line.split("#")[0].strip()

            if line:  # Validate and add URL
                if not is_valid_git_url(line):
                    log_error(
                        f"Skipping invalid URL at line {line_num}",
                        context=f"File: {packages_file}, URL: {line}",
                    )
                    continue
                repos.append(line)

    return repos


def read_pipx_packages_file(script_dir):
    """Read PyPI package names from the pipx-packages file.

    Format: one package name per line, `#` for comments (full-line or inline).
    These are installed per-user via pipx, not apt (see install_pipx_packages).
    """
    packages_file = script_dir / "packages/debian-pipx-packages.txt"
    if not packages_file.exists():
        return []

    packages = []
    with open(packages_file, "r") as f:
        for line_num, line in enumerate(f, 1):
            line = line.strip()
            # Skip empty lines and full-line comments
            if not line or line.startswith("#"):
                continue

            # Handle inline comments
            if "#" in line:
                line = line.split("#")[0].strip()

            if line:
                # PyPI distribution names: letters/digits/._- only. Reject
                # anything else so a malformed line can't reach the shell.
                if not re.match(r"^[A-Za-z0-9][A-Za-z0-9._-]*$", line):
                    log_error(
                        f"Skipping invalid pipx package at line {line_num}",
                        context=f"File: {packages_file}, name: {line}",
                    )
                    continue
                packages.append(line)

    return packages


def read_rustup_components_file(script_dir):
    """Read rustup component names from the rustup-components file.

    Format: one component per line, `#` for comments (full-line or inline).
    Added to the stable toolchain by install_rust_toolchain.
    """
    packages_file = script_dir / "packages/debian-rustup-components.txt"
    if not packages_file.exists():
        return []

    components = []
    with open(packages_file, "r") as f:
        for line_num, line in enumerate(f, 1):
            line = line.split("#")[0].strip()
            if not line:
                continue
            # Component names: lowercase letters/digits and - only, so a
            # malformed line can't reach rustup as an option.
            if not re.match(r"^[a-z0-9][a-z0-9-]*$", line):
                log_error(
                    f"Skipping invalid rustup component at line {line_num}",
                    context=f"File: {packages_file}, name: {line}",
                )
                continue
            components.append(line)

    return components


def is_safe_dest_path(dest_path):
    """Validate that destination path doesn't escape home directory"""
    # Reject absolute paths and path traversal attempts
    if dest_path.startswith("/"):
        return False
    # Normalize and check for .. components
    normalized = os.path.normpath(dest_path)
    if normalized.startswith(".."):
        return False
    if "/.." in normalized or normalized == "..":
        return False
    return True


def read_git_dotfiles_file(script_dir):
    """Read git repository URLs from git-dotfiles file
    Format: repo-url destination-directory
    """
    packages_file = script_dir / "packages/debian-git-dotfiles.txt"
    if not packages_file.exists():
        return []

    repos = []
    with open(packages_file, "r") as f:
        for line_num, line in enumerate(f, 1):
            line = line.strip()
            # Skip empty lines and full-line comments
            if not line or line.startswith("#"):
                continue

            # Handle inline comments
            if "#" in line:
                line = line.split("#")[0].strip()

            if line:  # Parse and validate URL and destination
                parts = line.split()
                if len(parts) >= 2:
                    url, dest_dir = parts[0], parts[1]
                    # Validate URL
                    if not is_valid_git_url(url):
                        log_error(
                            f"Skipping invalid URL at line {line_num}",
                            context=f"File: {packages_file}, URL: {url}",
                        )
                        continue
                    # Validate destination path
                    if not is_safe_dest_path(dest_dir):
                        log_error(
                            f"Skipping unsafe destination at line {line_num}",
                            context=f"File: {packages_file}, dest: {dest_dir}",
                        )
                        continue
                    repos.append((url, dest_dir))

    return repos


def clone_and_build_repos(repos, username, tui, start_row):
    """Clone git repos to ~/.local/src and build them"""
    if not repos:
        return True, None, start_row

    home_dir = get_user_home(username)
    src_dir = home_dir / ".local" / "src"

    # Create .local/src directory
    src_dir.mkdir(parents=True, exist_ok=True)

    # Prevent root-owned ~/.local and ~/.local/src (not recursive: see
    # chown_paths_to_user).
    chown_paths_to_user([src_dir], username, home_dir)

    failed_repos = []
    progress_row = start_row
    start_row += 1

    for i, repo_url in enumerate(repos, 1):
        # Extract repo name from URL
        repo_name = repo_url.rstrip("/").split("/")[-1].replace(".git", "")
        repo_path = src_dir / repo_name

        # Update progress line
        progress_msg = f"Cloning Repo {i}/{len(repos)}: {repo_name}"
        tui.show_message(progress_row, 4, progress_msg.ljust(60), color_pair=0)
        tui.stdscr.refresh()

        try:
            # Clone the repository
            if not repo_path.exists():
                subprocess.run(
                    ["git", "clone", repo_url, str(repo_path)],
                    check=True,
                    capture_output=True,
                    text=True,
                    timeout=300,  # 5 minute timeout for clone
                )
                # Set ownership
                try:
                    subprocess.run(
                        ["chown", "-R", f"{username}:{username}", str(repo_path)],
                        check=True,
                        capture_output=True,
                    )
                except subprocess.CalledProcessError:
                    pass  # Continue even if chown fails

            # Add safe.directory to allow root to access user-owned repo
            subprocess.run(
                [
                    "git",
                    "config",
                    "--global",
                    "--add",
                    "safe.directory",
                    str(repo_path),
                ],
                check=True,
                capture_output=True,
            )

            # Check if Makefile exists before building
            makefile_path = repo_path / "Makefile"
            if not makefile_path.exists():
                raise FileNotFoundError(f"No Makefile found in {repo_path}")

            # Build with make
            subprocess.run(
                ["make"],
                cwd=str(repo_path),
                check=True,
                capture_output=True,
                text=True,
                timeout=600,  # 10 minute timeout for build
            )

            # Install with sudo make install
            subprocess.run(
                ["make", "install"],
                cwd=str(repo_path),
                check=True,
                capture_output=True,
                text=True,
                timeout=300,  # 5 minute timeout for install
            )

        except (
            subprocess.CalledProcessError,
            subprocess.TimeoutExpired,
            FileNotFoundError,
        ) as e:
            # Log error
            log_error(
                f"Failed to build {repo_name}",
                e,
                context=f"Working directory: {repo_path}",
            )
            failed_repos.append(repo_name)

    # Summary
    if failed_repos:
        return False, failed_repos, start_row

    return True, None, start_row


def clone_dotfiles_home(repos, username, tui, start_row):
    """Clone git repos directly to home directory (no build)"""
    if not repos:
        return True, None, None, [], start_row

    home_dir = get_user_home(username)

    backup_dir = None
    backed_up_items = []
    failed_repos = []
    progress_row = start_row
    start_row += 1

    for i, (repo_url, dest_dir) in enumerate(repos, 1):
        # Extract repo name from URL for display
        repo_name = repo_url.rstrip("/").split("/")[-1].replace(".git", "")
        repo_path = home_dir / dest_dir

        # Update progress line
        progress_msg = f"Cloning Repo {i}/{len(repos)}: {dest_dir}"
        tui.show_message(progress_row, 4, progress_msg.ljust(60), color_pair=0)
        tui.stdscr.refresh()

        try:
            # Back up existing directory if it exists
            if repo_path.exists():
                if backup_dir is None:
                    backup_dir = get_backup_dir(home_dir)
                    backup_dir.mkdir(parents=True, exist_ok=True)

                # Back up to preserve structure
                backup_path = backup_dir / dest_dir
                backup_path.parent.mkdir(parents=True, exist_ok=True)

                # Move existing directory to backup
                shutil.move(str(repo_path), str(backup_path))
                backed_up_items.append(dest_dir)

            # Clone the repository
            subprocess.run(
                ["git", "clone", repo_url, str(repo_path)],
                check=True,
                capture_output=True,
                text=True,
                timeout=300,  # 5 minute timeout for clone
            )

            # Set ownership: the repo itself, recursively...
            try:
                subprocess.run(
                    ["chown", "-R", f"{username}:{username}", str(repo_path)],
                    check=True,
                    capture_output=True,
                )
            except subprocess.CalledProcessError:
                pass  # Continue even if chown fails
            # ...and the parent dirs git created as root (e.g. ~/d/projects).
            chown_paths_to_user([repo_path], username, home_dir)

        except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
            # Log error
            log_error(f"Failed to clone {repo_name} to {dest_dir}", e)
            failed_repos.append(dest_dir)

    # Set ownership of backup directory if created
    if backup_dir and backup_dir.exists():
        try:
            subprocess.run(
                ["chown", "-R", f"{username}:{username}", str(backup_dir)],
                check=True,
                capture_output=True,
            )
        except subprocess.CalledProcessError:
            pass  # Continue even if chown fails

    # Summary
    if failed_repos:
        return False, failed_repos, backup_dir, backed_up_items, start_row

    return True, None, backup_dir, backed_up_items, start_row


def read_packages_file(script_dir):
    """Read package names from apt-packages file"""
    packages_file = script_dir / "packages/debian-apt-packages.txt"
    if not packages_file.exists():
        return []

    packages = []
    with open(packages_file, "r") as f:
        for line in f:
            line = line.strip()
            # Skip empty lines and full-line comments
            if not line or line.startswith("#"):
                continue

            # Handle inline comments (e.g., "emacs  # text editor")
            if "#" in line:
                line = line.split("#")[0].strip()

            if line:  # Only add if there's a package name
                packages.append(line)

    return packages


def is_package_installed(package_name):
    """Check if a package is already installed"""
    try:
        result = subprocess.run(
            ["dpkg-query", "-W", "-f=${Status}", package_name],
            capture_output=True,
            text=True,
            timeout=10,
        )
        return "install ok installed" in result.stdout
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired):
        return False


def get_debian_codename():
    """Return the running Debian release codename (e.g. "trixie").

    Reads VERSION_CODENAME from /etc/os-release so third-party repo lines
    track whatever release the machine is actually on, instead of being
    pinned to a codename that disappears at the next Debian upgrade.
    Returns None if it cannot be determined.
    """
    try:
        with open("/etc/os-release", "r") as f:
            for line in f:
                key, _, value = line.partition("=")
                if key == "VERSION_CODENAME":
                    return value.strip().strip('"') or None
    except (OSError, IOError):
        pass
    return None


def read_third_party_packages_file(script_dir):
    """Read third-party package repository configurations
    Format: package_name | key_url | repo_line
    Returns list of tuples: (package_name, key_url, repo_line)

    The placeholder {codename} in any field is substituted with the running
    Debian release codename (from /etc/os-release). Lines using {codename}
    are skipped if the codename cannot be determined.
    """
    packages_file = script_dir / "packages/debian-third-party-apt-packages.txt"
    if not packages_file.exists():
        return []

    codename = get_debian_codename()

    repos = []
    with open(packages_file, "r") as f:
        for line_num, line in enumerate(f, 1):
            line = line.strip()
            # Skip empty lines and comments
            if not line or line.startswith("#"):
                continue

            # Parse the line
            parts = [part.strip() for part in line.split("|")]
            if len(parts) != 3:
                log_error(
                    f"Skipping invalid line {line_num} in third-party-apt-packages",
                    context=f"File: {packages_file}, content: {line}",
                )
                continue

            package_name, key_url, repo_line = parts

            if "{codename}" in line:
                if not codename:
                    log_error(
                        f"Skipping line {line_num} in third-party-apt-packages: "
                        "could not determine Debian codename from /etc/os-release",
                        context=f"File: {packages_file}, content: {line}",
                    )
                    continue
                key_url = key_url.replace("{codename}", codename)
                repo_line = repo_line.replace("{codename}", codename)

            repos.append((package_name, key_url, repo_line))

    return repos


def setup_third_party_repos(repos, tui, start_row):
    """Setup third-party APT repositories"""
    if not repos:
        return True, None, start_row

    tui.show_progress(start_row, "Setting up third-party repositories...", success=None)
    tui.stdscr.refresh()

    keyrings_dir = Path("/usr/share/keyrings")
    sources_dir = Path("/etc/apt/sources.list.d")

    # Create keyrings directory if it doesn't exist
    try:
        keyrings_dir.mkdir(parents=True, exist_ok=True)
    except (OSError, IOError) as e:
        log_error("Failed to create keyrings directory", e)
        tui.show_progress(
            start_row, "Setting up third-party repositories...", success=False
        )
        return False, f"Failed to create keyrings directory: {e}", start_row + 1

    failed_repos = []

    for package_name, key_url, repo_line in repos:
        try:
            # Download and install GPG key
            key_filename = f"{package_name}-archive-keyring.gpg"
            key_path = keyrings_dir / key_filename

            # Download key
            result = run_command_with_retry(
                ["curl", "-fsSL", key_url],
                max_retries=3,
                check=True,
                capture_output=True,
                timeout=30,
            )

            # Dearmor and save key
            subprocess.run(
                ["gpg", "--dearmor", "--yes", "-o", str(key_path)],
                input=result.stdout,
                check=True,
                timeout=10,
            )

            # Add repository to sources.list.d
            sources_file = sources_dir / f"{package_name}.list"
            with open(sources_file, "w") as f:
                f.write(f"{repo_line}\n")

        except (subprocess.CalledProcessError, subprocess.TimeoutExpired, IOError) as e:
            failed_repos.append(package_name)
            # Log error but continue with other repos
            log_error(f"Failed to setup repository for {package_name}", e)

    if failed_repos:
        tui.show_progress(
            start_row, "Setting up third-party repositories...", success=False
        )
        return False, failed_repos, start_row + 1

    tui.show_progress(start_row, "Setting up third-party repositories...", success=True)
    return True, None, start_row + 1


def install_packages(packages, tui, start_row):
    """Install packages using apt, showing progress for each one"""
    if not packages:
        return True, None, start_row

    # Enable non-free repositories
    tui.show_progress(start_row, "Enabling non-free repositories...", success=None)
    tui.stdscr.refresh()

    try:
        # DEB822 format (Debian 12+)
        sources_path = Path("/etc/apt/sources.list.d/debian.sources")
        if sources_path.exists():
            content = sources_path.read_text()
            new_content = re.sub(
                r"^Components:\s*main\s*$",
                "Components: main contrib non-free non-free-firmware",
                content,
                flags=re.MULTILINE,
            )
            if new_content != content:
                sources_path.write_text(new_content)

        # Traditional format (Debian 11 and older)
        list_path = Path("/etc/apt/sources.list")
        if list_path.exists():
            content = list_path.read_text()
            lines = content.splitlines()
            new_lines = []
            for line in lines:
                if line.strip().startswith("deb ") or line.strip().startswith(
                    "deb-src "
                ):
                    if " main" in line and "contrib" not in line:
                        line = line + " contrib non-free non-free-firmware"
                new_lines.append(line)
            new_content = "\n".join(new_lines) + "\n"
            if new_content != content:
                list_path.write_text(new_content)

        tui.show_progress(start_row, "Enabling non-free repositories...", success=True)
        start_row += 1
    except Exception as e:
        tui.show_progress(start_row, "Enabling non-free repositories...", success=False)
        log_error("Failed to enable non-free repositories", e)

    # Update apt cache first. A single unreachable repo makes `apt-get update`
    # exit non-zero; treat that as a warning and press on rather than aborting
    # the entire package install — the working repos still have usable indexes.
    tui.show_progress(start_row, "Updating package cache...", success=None)
    tui.stdscr.refresh()

    try:
        result = apt_get(["update"], check=False, timeout=600)
        ok = result.returncode == 0
        tui.show_progress(start_row, "Updating package cache...", success=ok)
        if not ok:
            log_error(
                "apt-get update exited non-zero (a repo may be unreachable); "
                "continuing with existing indexes"
            )
        start_row += 1
    except subprocess.TimeoutExpired as e:
        tui.show_progress(start_row, "Updating package cache...", success=False)
        log_error("apt-get update timed out; continuing with existing indexes", e)
        start_row += 1

    # Upgrade existing packages. Non-fatal: if the upgrade fails or times out we
    # still want to install the requested packages.
    tui.show_progress(start_row, "Upgrading system packages...", success=None)
    tui.stdscr.refresh()

    try:
        apt_get(["upgrade", "-y"], check=True, timeout=3600)
        tui.show_progress(start_row, "Upgrading system packages...", success=True)
        start_row += 1
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        tui.show_progress(start_row, "Upgrading system packages...", success=False)
        log_error("Failed to upgrade system packages; continuing", e)
        start_row += 1

    # Install everything in one apt call (fast: triggers run once), showing
    # each listed package as apt finishes it. If the batch fails (e.g. one
    # unknown package name makes apt refuse all of them), fall back to one
    # package at a time so the failures name exact packages.
    failed_packages = []
    already_installed = [p for p in packages if is_package_installed(p)]
    to_install = [p for p in packages if p not in already_installed]

    progress_row = start_row
    start_row += 1
    shown = 0

    def show(package):
        nonlocal shown
        shown += 1
        progress_msg = f"Installing Package {shown}/{len(packages)}: {package[:30]}"
        tui.show_message(progress_row, 4, progress_msg.ljust(60), color_pair=0)
        tui.stdscr.refresh()

    for package in already_installed:
        show(package)

    pending = set(to_install)

    def on_installed(name):
        if name in pending:
            pending.discard(name)
            show(name)

    if to_install:
        try:
            apt_install_batch(to_install, on_installed)
            # Names apt doesn't print as-is (e.g. virtual packages).
            for package in to_install:
                if package in pending:
                    pending.discard(package)
                    show(package)
        except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
            log_error("Batch apt install failed; installing one at a time", e)
            # Finish configuring anything the failed batch left half-done.
            try:
                subprocess.run(
                    ["dpkg", "--configure", "-a"],
                    env=dict(os.environ, DEBIAN_FRONTEND="noninteractive"),
                    capture_output=True,
                    stdin=APT_STDIN,
                    timeout=1800,
                )
            except subprocess.TimeoutExpired as e2:
                log_error("dpkg --configure -a timed out", e2)

            for package in to_install:
                if package not in pending:
                    continue  # finished during the batch, already shown
                pending.discard(package)
                show(package)
                if is_package_installed(package):
                    continue
                try:
                    apt_get(["install", "-y", package], check=True, timeout=600)
                except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
                    log_error(f"Failed to install package: {package}", e)
                    failed_packages.append(package)

    # Packages that predate this deploy (e.g. pulled in by the installer's
    # desktop task) carry apt's "automatic" mark, so a later autoremove deletes
    # them once their original parent package is removed. Pin them as manually
    # installed so they survive. Freshly installed packages are already manual.
    if already_installed:
        try:
            subprocess.run(
                ["apt-mark", "manual"] + already_installed,
                check=True,
                capture_output=True,
                timeout=300,
            )
        except (
            subprocess.CalledProcessError,
            subprocess.TimeoutExpired,
            FileNotFoundError,
        ) as e:
            log_error("Failed to apt-mark pre-installed packages as manual", e)

    # Summary
    if failed_packages:
        return False, failed_packages, start_row

    return True, None, start_row


def install_pipx_packages(packages, username, tui, start_row):
    """Install PyPI CLI apps via pipx, as the target user (never root).

    pipx is run through `runuser -u <username>`, which switches uid/gid and
    sets HOME via PAM, so the venvs land under the user's ~/.local/pipx and the
    entry points symlink into ~/.local/bin (on the user's PATH) rather than in
    /root. Idempotent: pipx exits non-zero with an "already installed" message
    when the package is present, which we treat as success.
    """
    if not packages:
        return True, None, start_row

    failed_packages = []

    progress_row = start_row
    start_row += 1

    for i, package in enumerate(packages, 1):
        progress_msg = f"Installing pipx Package {i}/{len(packages)}: {package[:30]}"
        tui.show_message(progress_row, 4, progress_msg.ljust(60), color_pair=0)
        tui.stdscr.refresh()

        try:
            subprocess.run(
                ["runuser", "-u", username, "--", "pipx", "install", package],
                check=True,
                capture_output=True,
                text=True,
                timeout=600,
            )
        except subprocess.CalledProcessError as e:
            # Already-installed is not a failure — pipx reports it on stdout.
            output = (e.stdout or "") + (e.stderr or "")
            if "already seems to be installed" in output:
                continue
            log_error(f"Failed to install pipx package: {package}", e)
            failed_packages.append(package)
        except subprocess.TimeoutExpired as e:
            log_error(f"Timed out installing pipx package: {package}", e)
            failed_packages.append(package)

    if failed_packages:
        return False, failed_packages, start_row

    return True, None, start_row


def install_rust_toolchain(username, tui, row, components=()):
    """Install the stable Rust toolchain for the user via rustup.

    rustup comes from the apt list; this runs `rustup default stable` as the
    target user (never root) so the toolchain lands in the user's ~/.rustup,
    then adds COMPONENTS (packages/debian-rustup-components.txt) to it.
    Non-interactive, and a no-op when they are already installed. Skipped
    (success) when rustup isn't installed, e.g. if its apt install failed.

    Returns: (success, error_message, row)
    """
    if not shutil.which("rustup"):
        return True, None, row

    tui.show_progress(row, "Installing Rust stable toolchain...", success=None)
    tui.stdscr.refresh()

    commands = [["rustup", "default", "stable"]]
    if components:
        commands.append(["rustup", "component", "add", *components])
    try:
        for cmd in commands:
            subprocess.run(
                ["runuser", "-u", username, "--", *cmd],
                check=True,
                capture_output=True,
                text=True,
                timeout=1200,
            )
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        log_error("Failed to install Rust stable toolchain", e)
        tui.show_progress(row, "Installing Rust stable toolchain...", success=False)
        output = getattr(e, "stderr", None) or str(e)
        return False, output, row + 1

    tui.show_progress(row, "Installing Rust stable toolchain...", success=True)
    return True, None, row + 1


def install_rust_books(username, tui, row):
    """Install the Rust books from rustup's local docs into Emacs devdocs.

    Runs `rustbooks install rustup` (dotfiles-overlay ~/.local/bin) as the
    user, after install_rust_toolchain has added rust-docs. The books from
    GitHub need mdbook from archbox and are installed by setup_archbox.
    Skipped (success) when rustbooks or rustup isn't there.

    Returns: (success, error_message, row)
    """
    home = get_user_home(username)
    rustbooks = Path(home) / ".local/bin/rustbooks"
    if not (rustbooks.exists() and shutil.which("rustup")):
        return True, None, row

    label = "Installing Rust books into Emacs devdocs..."
    tui.show_progress(row, label, success=None)
    tui.stdscr.refresh()
    try:
        subprocess.run(
            user_session_command(username, ["rustbooks", "install", "rustup"]),
            check=True, capture_output=True, text=True, timeout=600,
            cwd=home,
        )
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        log_error("Failed to install Rust books", e)
        tui.show_progress(row, label, success=False)
        output = getattr(e, "stderr", None) or str(e)
        return False, output, row + 1
    tui.show_progress(row, label, success=True)
    return True, None, row + 1


def install_claude_code(username, script_dir, tui, row):
    """Install Claude Code for the target user

    Runs the install-debian-claude-code.sh script as the target user so the
    binary lands in ~/.local/bin/claude with correct ownership. The script is
    idempotent: an existing install is skipped (the binary self-updates).
    """
    install_script = script_dir / "scripts/install-debian-claude-code.sh"

    if not install_script.exists():
        return True, None, row  # Script not present, skip silently

    tui.show_progress(row, "Installing Claude Code...", success=None)
    tui.stdscr.refresh()

    try:
        # Read script content as root (who can access the dotfiles dir)
        # and pipe it to bash running as the target user
        with open(install_script, "r") as f:
            script_content = f.read()

        # Run as target user, passing script via stdin
        subprocess.run(
            ["su", "-c", "bash -s", username],
            input=script_content.encode(),
            check=True,
            capture_output=True,
            timeout=600,  # 10 minute timeout for download
        )
        tui.show_progress(row, "Installing Claude Code...", success=True)
        return True, None, row + 1
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        error_msg = e.stderr.decode() if hasattr(e, "stderr") and e.stderr else str(e)

        log_error(
            f"Claude Code Installation Error for user {username}",
            e,
            context=f"Script: {install_script}",
        )
        tui.show_progress(row, "Installing Claude Code...", success=False)
        return False, error_msg, row + 1


def get_backup_dir(home_dir):
    """Find next available backup directory name"""
    backup_base = home_dir / ".backup"
    if not backup_base.exists():
        return backup_base

    counter = 2
    while True:
        backup_dir = home_dir / f".backup{counter}"
        if not backup_dir.exists():
            return backup_dir
        counter += 1


def overlay_source_files(overlay_dir):
    """The files under overlay_dir to deploy, as dsync picks them: tracked
    by git plus new ones that aren't ignored, so repo junk (__pycache__,
    Emacs history and the like in the repo's copy of the config) never
    deploys. Falls back to every file when git can't list them (no git,
    not a checkout).

    deploy runs as root on the user's checkout, which git refuses to read
    without safe.directory.
    """
    overlay_dir = Path(overlay_dir)
    try:
        proc = subprocess.run(
            ["git", "-c", "safe.directory=*", "-C", str(overlay_dir), "ls-files",
             "--cached", "--others", "--exclude-standard", "-z", "--", "."],
            capture_output=True)
        listed = proc.stdout.decode().split("\0") if proc.returncode == 0 else None
    except (OSError, AttributeError, TypeError):
        listed = None
    if listed is None:
        return sorted(Path(root) / f for root, _, files in os.walk(overlay_dir)
                      for f in files)
    files = {overlay_dir / rel for rel in listed if rel}
    # Staged files deleted from the working tree are listed too: skip them.
    return sorted(f for f in files if f.is_file() or f.is_symlink())


def deploy_overlay(username, script_dir):
    """Deploy all files from dotfiles-overlay/ to their corresponding system locations

    The dotfiles-overlay/ directory is a filesystem mirror:
      dotfiles-overlay/home/new-user/.bashrc  -> /home/<username>/.bashrc
      dotfiles-overlay/etc/keyd/default.conf  -> /etc/keyd/default.conf
      dotfiles-overlay/usr/local/bin/myscript -> /usr/local/bin/myscript

    Home directory files (dotfiles-overlay/home/new-user/) get backup + chown treatment.
    All other files are copied directly.

    Returns: (success, error_message, backup_dir, backed_up_items)
    """
    overlay_dir = script_dir / "dotfiles-overlay"

    if not overlay_dir.exists():
        return False, "dotfiles-overlay/ directory doesn't exist", None, []

    home_dir = get_user_home(username)

    backup_dir = None
    backed_up_items = []
    failed_files = []
    home_dest_files = []

    for src_file in overlay_source_files(overlay_dir):
        # Calculate relative path from dotfiles-overlay/
        relative_path = src_file.relative_to(overlay_dir)
        relative_parts = relative_path.parts

        # Determine if this is a home directory file
        is_home_file = (
            len(relative_parts) > 2
            and relative_parts[0] == "home"
            and relative_parts[1] == "new-user"
        )

        if is_home_file:
            # Map dotfiles-overlay/home/new-user/X -> /home/<username>/X
            home_relative = Path(*relative_parts[2:])  # strip home/new-user/
            dest_file = home_dir / home_relative
        else:
            # Map dotfiles-overlay/X -> /X
            dest_file = Path("/") / relative_path

        try:
            if is_home_file:
                # Back up existing home directory files
                if dest_file.exists() or dest_file.is_symlink():
                    if backup_dir is None:
                        backup_dir = get_backup_dir(home_dir)
                        backup_dir.mkdir(parents=True, exist_ok=True)

                    backup_path = backup_dir / home_relative
                    backup_path.parent.mkdir(parents=True, exist_ok=True)
                    shutil.move(str(dest_file), str(backup_path))

                    display = f"~/{home_relative}"
                    backed_up_items.append(display)
            else:
                # Back up an existing system file the first time we touch it,
                # so the original is recoverable (home files are backed up
                # above; system files would otherwise be clobbered silently).
                if dest_file.exists() or dest_file.is_symlink():
                    sys_backup = Path(str(dest_file) + ".dotfiles.bak")
                    if not sys_backup.exists():
                        try:
                            shutil.copy2(dest_file, sys_backup)
                        except (OSError, IOError) as e:
                            log_error(
                                f"Failed to back up system file {dest_file}", e
                            )

            # Create parent directories
            dest_file.parent.mkdir(parents=True, exist_ok=True)

            # Copy file
            shutil.copy2(src_file, dest_file)

            # Make scripts executable for system files
            if not is_home_file:
                if (
                    dest_file.suffix == ".sh"
                    or "bin" in dest_file.parts
                    or "dispatcher.d" in dest_file.parts
                    or "system-sleep" in dest_file.parts
                    or "acpi" in dest_file.parts
                ):
                    os.chmod(dest_file, 0o755)

            # Ownership is fixed after the loop (file + parent dirs).
            if is_home_file:
                home_dest_files.append(dest_file)

        except (OSError, IOError, subprocess.CalledProcessError) as e:
            log_error(f"Failed to deploy: {src_file} -> {dest_file}", e)
            failed_files.append((str(relative_path), str(e)))
            continue

    # Change ownership of backup directory if created
    if backup_dir and backup_dir.exists():
        try:
            subprocess.run(
                ["chown", "-R", f"{username}:{username}", str(backup_dir)],
                check=True,
                capture_output=True,
            )
        except subprocess.CalledProcessError:
            pass

    # Give the user the deployed files and the directories created for them
    # (like ~/.config), and nothing else under home.
    chown_paths_to_user(home_dest_files, username, home_dir)

    if failed_files:
        error_msg = f"Failed to deploy: {', '.join([f[0] for f in failed_files])}"
        return False, error_msg, backup_dir, backed_up_items

    return True, None, backup_dir, backed_up_items


def deploy_patches_to_system(script_dir):
    """Apply patch files from dotfiles-patches/ to their corresponding system locations

    Files under dotfiles-patches/ contain key=value lines (and comments) that are
    merged into existing system files. The directory structure mirrors the
    filesystem: dotfiles-patches/etc/systemd/logind.conf -> /etc/systemd/logind.conf

    Returns: (success, error_message)
    """
    patches_dir = script_dir / "dotfiles-patches"

    if not patches_dir.exists():
        return True, None  # No patches to apply, not an error

    deployed_files = []
    failed_files = []

    # Walk through dotfiles-patches/ directory
    for root, dirs, files in os.walk(patches_dir):
        for file in files:
            src_file = Path(root) / file

            # Calculate destination path: dotfiles-patches/etc/foo/bar -> /etc/foo/bar
            relative_path = src_file.relative_to(patches_dir)
            dest_file = Path("/") / relative_path

            try:
                # Read patch content (non-empty, non-comment lines)
                with open(src_file, "r") as f:
                    patch_lines = [
                        line.strip()
                        for line in f
                        if line.strip() and not line.strip().startswith("#")
                    ]

                if dest_file.exists():
                    # Read existing config
                    with open(dest_file, "r") as f:
                        existing_lines = [l.strip() for l in f.readlines()]

                    # Check if any patch lines are missing
                    needs_update = any(
                        line not in existing_lines for line in patch_lines
                    )

                    if needs_update:
                        # Backup original
                        backup_path = Path(str(dest_file) + ".bak")
                        shutil.copy2(dest_file, backup_path)

                        # Append missing lines
                        with open(dest_file, "a") as f:
                            f.write("\n# Added by dotfiles deployment\n")
                            for patch_line in patch_lines:
                                if patch_line not in existing_lines:
                                    f.write(patch_line + "\n")

                        deployed_files.append(str(relative_path))
                else:
                    # Create new file with patch content
                    dest_file.parent.mkdir(parents=True, exist_ok=True)
                    with open(dest_file, "w") as f:
                        for patch_line in patch_lines:
                            f.write(patch_line + "\n")
                    deployed_files.append(str(relative_path))

            except (IOError, OSError) as e:
                log_error(f"Failed to apply patch: {relative_path}", e)
                failed_files.append((str(relative_path), str(e)))
                continue

    if failed_files:
        error_msg = (
            f"Failed to apply patches: {', '.join([f[0] for f in failed_files])}"
        )
        return False, error_msg

    return True, None


def configure_keyd():
    """Enable and restart keyd service to apply configuration.

    Called after deploy_system_configs to apply the new keyd configuration.
    Returns: (success, error_message)
    """
    # Check if systemctl is available
    if not shutil.which("systemctl"):
        return True, None  # Not a systemd system

    # Check if keyd package is installed (Debian-specific)
    # Note: The binary may be named differently (e.g., keyd.rvaiya on Debian)
    # so we check for the package instead of the binary
    try:
        result = subprocess.run(
            ["dpkg-query", "-W", "-f=${Status}", "keyd"],
            capture_output=True,
            text=True,
            timeout=5,
        )
        if "install ok installed" not in result.stdout:
            return True, None  # keyd not installed
    except (
        subprocess.CalledProcessError,
        subprocess.TimeoutExpired,
        FileNotFoundError,
    ):
        return True, None  # dpkg not available or keyd not installed

    try:
        # Enable keyd service
        subprocess.run(
            ["systemctl", "enable", "keyd"], check=True, capture_output=True, timeout=10
        )

        # Restart keyd to apply new config
        subprocess.run(
            ["systemctl", "restart", "keyd"],
            check=True,
            capture_output=True,
            timeout=10,
        )
        return True, None
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        error_msg = f"Failed to configure keyd: {str(e)}"
        log_error("Failed to configure keyd service", e)
        # Don't fail the whole deployment if just the service restart fails,
        # but return False so it can be reported
        return False, error_msg


# The focus console: kmscon on one virtual terminal, for working with no
# graphical session (and so no web browser).  kmscon draws with the system
# fonts, so characters the kernel console's 512-glyph font lacks still show.
# Only this one terminal gets it: tty1 and the rest keep the plain kernel
# console, which works whatever happens to kmscon.
FOCUS_CONSOLE_TTY = "tty2"
FOCUS_CONSOLE_UNIT = f"kmsconvt@{FOCUS_CONSOLE_TTY}.service"
BACKPORTS_LIST = Path("/etc/apt/sources.list.d/backports.list")


def backports_line(codename):
    """The apt source line for the backports of the Debian release CODENAME."""
    return f"deb http://deb.debian.org/debian {codename}-backports main"


def configure_focus_console():
    """Install kmscon and put it on FOCUS_CONSOLE_TTY.

    kmscon is not in Debian stable itself, only in its backports, so this
    adds that source (apt never upgrades other packages from it by itself)
    and installs kmscon from it.  The unit is enabled, not started: it
    takes over the terminal the next time it is switched to or at the next
    boot, so a login in progress there is not cut off.
    Returns: (success, error_message)
    """
    if not shutil.which("systemctl"):
        return True, None  # Not a systemd system

    try:
        if not is_package_installed("kmscon"):
            codename = get_debian_codename()
            if not codename:
                return False, "kmscon: could not determine the Debian codename"
            line = backports_line(codename) + "\n"
            if not BACKPORTS_LIST.exists() or BACKPORTS_LIST.read_text() != line:
                BACKPORTS_LIST.write_text(line)
            apt_get(["update"], check=False, timeout=600)
            apt_get(
                ["install", "-y", "-t", f"{codename}-backports", "kmscon"],
                check=True,
                timeout=600,
            )

        subprocess.run(
            ["systemctl", "enable", FOCUS_CONSOLE_UNIT],
            check=True,
            capture_output=True,
            timeout=10,
        )
        return True, None
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired, OSError) as e:
        log_error("Failed to set up the focus console (kmscon)", e)
        return False, f"Failed to set up kmscon on {FOCUS_CONSOLE_TTY}: {e}"


GRUB_DEFAULTS = Path("/etc/default/grub")
GRUB_DEFAULTS_DIR = Path("/etc/default/grub.d")
GRUB_CFG = Path("/boot/grub/grub.cfg")


def configure_grub():
    """Regenerate grub.cfg when GRUB's settings are newer than it.

    Called after deploy_patches_to_system, whose /etc/default/grub.d files
    take effect only once update-grub has run.
    Returns: (success, error_message)
    """
    if not shutil.which("update-grub") or not GRUB_CFG.exists():
        return True, None  # Not a GRUB system

    sources = [GRUB_DEFAULTS, *GRUB_DEFAULTS_DIR.glob("*.cfg")]
    built = GRUB_CFG.stat().st_mtime
    if not any(src.exists() and src.stat().st_mtime > built for src in sources):
        return True, None

    try:
        subprocess.run(["update-grub"], check=True, capture_output=True, timeout=300)
        return True, None
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        log_error("Failed to regenerate grub.cfg", e)
        return False, f"Failed to regenerate grub.cfg: {str(e)}"


SYNCTHING_UNIT = "syncthing.service"
SYSTEMD_USER_UNIT_DIR = Path("/usr/lib/systemd/user")
SYNCTHING_UNIT_FILE = SYSTEMD_USER_UNIT_DIR / SYNCTHING_UNIT


def configure_syncthing(username):
    """Enable Debian's syncthing user unit for the user, and start it if
    their systemd user manager is running.

    Same result as `systemctl --user enable --now syncthing.service`: the
    unit has WantedBy=default.target, so enabling it is a symlink in
    ~/.config/systemd/user/default.target.wants. deploy.py runs as root and
    the user may have no session (no user bus), so make the symlink directly;
    without a session, syncthing starts at the next login. Syncthing's own
    state (~/.local/state/syncthing: keys, device id, folders) is created on
    first start and is not part of the dotfiles.

    Returns: (success, error_message)
    """
    if not SYNCTHING_UNIT_FILE.exists():
        return True, None  # syncthing not installed

    home = get_user_home(username)
    wants = home / ".config/systemd/user/default.target.wants"
    link = wants / SYNCTHING_UNIT
    try:
        wants.mkdir(parents=True, exist_ok=True)
        if not (link.is_symlink() and Path(os.readlink(link)) == SYNCTHING_UNIT_FILE):
            if link.is_symlink() or link.exists():
                link.unlink()
            link.symlink_to(SYNCTHING_UNIT_FILE)
        chown_paths_to_user([wants], username, home)
        pw = pwd.getpwnam(username)
        os.chown(link, pw.pw_uid, pw.pw_gid, follow_symlinks=False)
    except (OSError, KeyError) as e:
        log_error("Failed to enable syncthing user service", e)
        return False, f"Failed to enable syncthing: {e}"

    # Start it now if the user's manager is up (e.g. deploying from a
    # logged-in session); otherwise login starts it.
    try:
        uid = pwd.getpwnam(username).pw_uid
    except KeyError:
        return True, None
    if not Path(f"/run/user/{uid}/bus").exists():
        return True, None
    try:
        for cmd in (["systemctl", "--user", "daemon-reload"],
                    ["systemctl", "--user", "start", SYNCTHING_UNIT]):
            subprocess.run(user_session_command(username, cmd),
                           check=True, capture_output=True, timeout=30)
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired,
            FileNotFoundError) as e:
        log_error("Failed to start syncthing user service", e)
        return False, f"syncthing enabled but failed to start: {e}"
    return True, None


AUTO_TIMEZONE_HOOK = Path("/etc/NetworkManager/dispatcher.d/50-auto-timezone")


def detect_timezone():
    """Set the timezone from the machine's location, once, now.

    The overlay's NetworkManager hook does this on every network event, but
    none has happened since it was installed, so a fresh install would stay
    on the installer's UTC until the network next changes. The hook does
    nothing when it can't tell (offline, VPN, no answer).

    Returns the timezone now in effect, or None if it can't be read.
    """
    if AUTO_TIMEZONE_HOOK.is_file():
        try:
            subprocess.run(
                [str(AUTO_TIMEZONE_HOOK), "deploy", "connectivity-change"],
                capture_output=True, stdin=subprocess.DEVNULL, timeout=120,
            )
        except (subprocess.TimeoutExpired, OSError) as e:
            log_error("Timezone detection failed", e)
    try:
        zone = subprocess.run(
            ["timedatectl", "show", "-p", "Timezone", "--value"],
            capture_output=True, text=True, timeout=30,
        ).stdout.strip()
    except (subprocess.TimeoutExpired, OSError):
        return None
    return zone or None


SESSION_UNITS = ("pipewire.socket", "pipewire-pulse.socket", "wireplumber.service",
                 "gcr-ssh-agent.socket")


def start_session_units(username):
    """Start PipeWire and the SSH agent socket in the user's running
    session, if there is one.

    The apt packages enable these user units, but a systemd user manager
    that was already running when they were installed (deploying from a
    logged-in session) doesn't start them: no sound and no SSH agent
    (~/.xinitrc points SSH_AUTH_SOCK at gcr's socket) until the next login
    or reboot. Without a session there is nothing to do; login starts them.

    Returns: (success, error_message)
    """
    units = [u for u in SESSION_UNITS if (SYSTEMD_USER_UNIT_DIR / u).exists()]
    try:
        uid = pwd.getpwnam(username).pw_uid
    except KeyError:
        return True, None
    if not units or not Path(f"/run/user/{uid}/bus").exists():
        return True, None
    try:
        for cmd in (["systemctl", "--user", "daemon-reload"],
                    ["systemctl", "--user", "start", *units]):
            subprocess.run(user_session_command(username, cmd),
                           check=True, capture_output=True, timeout=30)
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired,
            FileNotFoundError) as e:
        log_error("Failed to start session user units", e)
        return False, f"audio / SSH agent units failed to start; log out and in: {e}"
    return True, None


def configure_fonts():
    """Refresh the font cache and enable fontconfig's user configuration.

    Called after deploy_overlay has copied any font files into place. Rebuilds
    the fontconfig cache (fc-cache) so newly deployed fonts are picked up, and
    enables the user-config drop-in (/etc/fonts/conf.d/50-user.conf) so a user's
    ~/.config/fontconfig is honored. Both steps are best-effort.

    Returns: (success, error_message)
    """
    errors = []

    # Rebuild the font cache so newly deployed fonts are picked up.
    try:
        subprocess.run(["fc-cache", "-f"], check=True, capture_output=True)
    except (subprocess.CalledProcessError, FileNotFoundError) as e:
        log_error("Failed to update font cache", e)
        errors.append("fc-cache failed")

    # Enable fontconfig user configuration (50-user.conf) if it's available and
    # not already enabled.
    user_conf_link = Path("/etc/fonts/conf.d/50-user.conf")
    user_conf_target = Path("/usr/share/fontconfig/conf.avail/50-user.conf")
    if not user_conf_link.exists() and user_conf_target.exists():
        try:
            user_conf_link.symlink_to(user_conf_target)
        except (OSError, IOError) as e:
            log_error(
                "Failed to enable fontconfig user configuration (50-user.conf)", e
            )
            errors.append("50-user.conf symlink failed")

    if errors:
        return False, "; ".join(errors)
    return True, None


def install_firefox_extensions(script_dir):
    """Install Firefox extensions via Enterprise Policies

    Returns: (success, error_message)
    """
    firefox_script = script_dir / "firefox/firefox-extensions.sh"

    if not firefox_script.exists():
        return True, None  # No script to run, not an error

    try:
        # Make script executable
        os.chmod(firefox_script, 0o755)

        # Run the script
        subprocess.run(
            [str(firefox_script)],
            check=True,
            capture_output=True,
            text=True,
            timeout=30,
        )

        return True, None

    except (subprocess.CalledProcessError, subprocess.TimeoutExpired, OSError) as e:
        error_msg = f"Failed to install Firefox extensions: {str(e)}"
        log_error("Failed to install Firefox extensions", e)
        return False, error_msg


def install_firefox_userjs(username, script_dir, tui, row):
    """Installs the custom user.js to all Firefox profiles.
    Creates a default profile if none exist.
    """
    userjs_src = script_dir / "firefox/firefox-user.js"

    if not userjs_src.exists():
        return True, None, row

    tui.show_progress(row, "Installing Firefox user.js...", success=None)
    tui.stdscr.refresh()

    try:
        home_dir = get_user_home(username)
        firefox_dir = home_dir / ".mozilla" / "firefox"
        # We learned that Firefox ESR on Debian ignores hardcoded profiles.ini setups
        # and instead creates hash-based locks (like Install3B6073811A6ABF12).
        # We must let Firefox generate its profile naturally first, then inject.

        # 1. Ensure mozilla/firefox directory exists with correct skeletal ownership
        firefox_dir.mkdir(parents=True, exist_ok=True)
        subprocess.run(
            ["chown", "-R", f"{username}:{username}", str(home_dir / ".mozilla")],
            check=True,
        )

        # 2. Run Headless Firefox briefly
        # This forces Firefox-ESR to generate its true default profile and its installs.ini hashes
        import glob

        p = None
        try:
            # We use Popen so that we don't block. Firefox writes profiles.ini
            # asynchronously, so poll for the generated profile (up to ~30s)
            # instead of guessing a fixed sleep that races on slow disks.
            # This exactly replicates the LARBS librewolf deployment method.
            cmd = "firefox-esr --headless || firefox --headless"
            p = subprocess.Popen(
                ["su", "-", username, "-c", cmd],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
            profiles = []
            for _ in range(60):
                time.sleep(0.5)
                profiles = glob.glob(str(firefox_dir / "*.default*"))
                if profiles:
                    break
        except Exception as e:
            log_error(f"Failed to bootstrap firefox profile: {e}")

        # 3. Find whatever profiles it generated
        profiles = glob.glob(str(firefox_dir / "*.default*"))

        installed = False
        for profile in profiles:
            dest = Path(profile) / "user.js"

            # Backup existing if present
            if dest.exists():
                backup = dest.with_name(f"user.js.backup.{int(time.time())}")
                shutil.copy2(dest, backup)
                subprocess.run(
                    ["chown", f"{username}:{username}", str(backup)], check=True
                )

            shutil.copy2(userjs_src, dest)
            subprocess.run(["chown", f"{username}:{username}", str(dest)], check=True)
            installed = True

        # 4. Kill the headless instance
        subprocess.run(["pkill", "-u", username, "-f", "firefox"], capture_output=True)
        try:
            p.terminate()
            p.wait(timeout=2)
        except Exception:
            pass

        if not installed:
            tui.show_progress(row, "Installing Firefox user.js...", success=False)
            return False, "Failed to find any Firefox profile directories.", row + 1

        tui.show_progress(row, "Installing Firefox user.js...", success=True)
        return True, None, row + 1

    except Exception as e:
        log_error("Failed to install Firefox user.js", e)
        tui.show_progress(row, "Installing Firefox user.js...", success=False)
        return False, str(e), row + 1


def install_tor_browser(username, script_dir, tui, row):
    """Install Tor Browser for the target user

    Runs the install-debian-tor-browser.sh script as the target user to ensure
    correct ownership of ~/.local/src/tor-browser and symlink.
    """
    install_script = script_dir / "scripts/install-debian-tor-browser.sh"

    if not install_script.exists():
        return True, None, row  # Script not present, skip silently

    tui.show_progress(row, "Installing Tor Browser...", success=None)
    tui.stdscr.refresh()

    try:
        # Read script content as root (who can access the dotfiles dir)
        # and pipe it to bash running as the target user
        with open(install_script, "r") as f:
            script_content = f.read()

        # Run as target user, passing script via stdin
        subprocess.run(
            ["su", "-c", "bash -s", username],
            input=script_content.encode(),
            check=True,
            capture_output=True,
            timeout=600,  # 10 minute timeout for download
        )
        tui.show_progress(row, "Installing Tor Browser...", success=True)
        return True, None, row + 1
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as e:
        error_msg = e.stderr.decode() if hasattr(e, "stderr") and e.stderr else str(e)

        log_error(
            f"Tor Browser Installation Error for user {username}",
            e,
            context=f"Script: {install_script}",
        )
        tui.show_progress(row, "Installing Tor Browser...", success=False)
        return False, error_msg, row + 1



# ── archbox (Arch Distrobox) ─────────────────────────────────────────────────

# Files the archbox scripts need, relative to the repo root. They are copied
# to a temporary directory the target user can read, because the repo is often
# cloned under /root (README: `su -` then `git clone`), which the user, and so
# the rootless container, cannot read.
ARCHBOX_FILES = [
    "packages/archbox.ini",
    "packages/arch-pacman-packages.txt",
    "packages/arch-aur-packages.txt",
    "packages/arch-npm-packages.txt",
    "scripts/create-archbox.sh",
    "scripts/install_arch_packages.py",
    "scripts/setup-steam.sh",
    "scripts/archbox/archbox-launcher-sync",
    "scripts/archbox/archbox-launcher-add.hook",
    "scripts/archbox/archbox-launcher-remove.hook",
    "scripts/archbox/archbox-host-commands",
]

ARCHBOX_LOG_FILE = LOG_FILE.replace(".log", "-archbox.log")

SUBID_START = 100000
SUBID_COUNT = 65536


def _next_free_subid(path):
    """Return the first id after every range in an /etc/subuid-style file."""
    next_free = SUBID_START
    try:
        with open(path) as f:
            for line in f:
                parts = line.strip().split(":")
                if len(parts) != 3:
                    continue
                try:
                    start, count = int(parts[1]), int(parts[2])
                except ValueError:
                    continue
                next_free = max(next_free, start + count)
    except FileNotFoundError:
        pass
    return next_free


def _has_subid(path, username):
    """True if the user already has a range in an /etc/subuid-style file."""
    try:
        with open(path) as f:
            return any(line.split(":", 1)[0] == username for line in f)
    except FileNotFoundError:
        return False


def ensure_subids(username, subuid_path="/etc/subuid", subgid_path="/etc/subgid"):
    """Give the user subordinate uid/gid ranges, which rootless podman needs.

    useradd normally assigns them on Debian, so this is usually a no-op.
    Returns True if ranges were added.
    """
    cmd = ["usermod"]
    if not _has_subid(subuid_path, username):
        start = _next_free_subid(subuid_path)
        cmd += ["--add-subuids", f"{start}-{start + SUBID_COUNT - 1}"]
    if not _has_subid(subgid_path, username):
        start = _next_free_subid(subgid_path)
        cmd += ["--add-subgids", f"{start}-{start + SUBID_COUNT - 1}"]
    if len(cmd) == 1:
        return False
    subprocess.run(cmd + [username], check=True, capture_output=True)
    return True


def is_lingering(username):
    """True if systemd lingering is enabled for the user."""
    return Path(f"/var/lib/systemd/linger/{username}").exists()


def enable_linger(username, wait_seconds=30):
    """Start the user's systemd manager so rootless podman has a session.

    deploy.py runs from root, so the target user may have no login session:
    no /run/user/<uid> and no user D-Bus, which rootless podman needs.
    Lingering starts user@<uid>.service without a login.
    """
    if not is_lingering(username):
        subprocess.run(
            ["loginctl", "enable-linger", username], check=True, capture_output=True
        )

    uid = pwd.getpwnam(username).pw_uid
    bus = Path(f"/run/user/{uid}/bus")
    deadline = time.monotonic() + wait_seconds
    while not bus.exists():
        if time.monotonic() > deadline:
            raise RuntimeError(f"user session bus {bus} did not appear")
        time.sleep(1)


def disable_linger(username):
    """Undo enable_linger(). Best effort."""
    try:
        subprocess.run(
            ["loginctl", "disable-linger", username], check=True, capture_output=True
        )
    except (subprocess.CalledProcessError, FileNotFoundError) as e:
        log_error(f"Failed to disable linger for {username}", e)


def stage_archbox_files(script_dir, username):
    """Copy ARCHBOX_FILES to a new directory under /tmp owned by the user.

    /tmp is shared with distrobox containers, so the scripts can run inside
    archbox from there. Returns the staging directory.
    """
    pw = pwd.getpwnam(username)
    stage = Path(tempfile.mkdtemp(prefix="dotfiles-archbox-"))
    for rel in ARCHBOX_FILES:
        src = script_dir / rel
        dest = stage / rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(src, dest)
    for path in [stage, *stage.rglob("*")]:
        os.chown(path, pw.pw_uid, pw.pw_gid)
    return stage


def user_session_command(username, cmd):
    """Wrap cmd so it runs as the user with their systemd session environment.

    Uses `env -i` for a predictable environment instead of `runuser -l`,
    which would read the user's login files (and could start X).
    """
    pw = pwd.getpwnam(username)
    home = pw.pw_dir
    run_dir = f"/run/user/{pw.pw_uid}"
    return [
        "runuser", "-u", username, "--",
        "env", "-i",
        f"HOME={home}",
        f"USER={username}",
        f"LOGNAME={username}",
        "SHELL=/bin/bash",
        f"TERM={os.environ.get('TERM', 'dumb')}",
        f"PATH={home}/.local/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin",
        f"XDG_RUNTIME_DIR={run_dir}",
        f"DBUS_SESSION_BUS_ADDRESS=unix:path={run_dir}/bus",
        *cmd,
    ]


# Lines that scripts/install_arch_packages.py prints with this prefix are
# shown on screen (e.g. "Installing pacman Package 3/63: ripgrep"); all other
# output only goes to the log. Keep in sync with that script.
PROGRESS_MARK = "[[progress]] "


def _run_logged(username, cmd, timeout, on_progress=None):
    """Run cmd as the user, appending all output to ARCHBOX_LOG_FILE and
    passing PROGRESS_MARK lines (without the mark) to on_progress.

    The log stays root-owned while it's being written: with the default
    fs.protected_regular, root may not open a file in sticky /tmp that another
    user owns. setup_archbox() hands it to the user once, at the end.
    """
    with open(ARCHBOX_LOG_FILE, "a") as log:
        os.chmod(ARCHBOX_LOG_FILE, 0o600)
        log.write(f"\n$ {' '.join(cmd)}\n")
        log.flush()

        def on_line(line):
            log.write(line)
            log.flush()
            if on_progress and line.startswith(PROGRESS_MARK):
                on_progress(line[len(PROGRESS_MARK):].strip())

        run_streaming(
            user_session_command(username, cmd),
            on_line,
            timeout,
            cwd=get_user_home(username),
        )


def give_log_to_user(username, path=None):
    """Make a log file (default ARCHBOX_LOG_FILE) owned by the user so they
    can read it without sudo. Must run after the last write (see
    _run_logged). Best effort."""
    try:
        pw = pwd.getpwnam(username)
        os.chown(path or ARCHBOX_LOG_FILE, pw.pw_uid, pw.pw_gid)
    except (FileNotFoundError, KeyError, PermissionError):
        pass


def give_logs_to_user(username):
    """Hand both of this run's logs (LOG_FILE and ARCHBOX_LOG_FILE) to the
    user. deploy.py registers this with atexit, so it runs after the last
    write on every exit path and no log is left owned by root."""
    for path in (LOG_FILE, ARCHBOX_LOG_FILE):
        give_log_to_user(username, path)


def setup_archbox(username, script_dir, tui, row):
    """Create the archbox container and install its packages and Steam.

    Runs the existing scripts as the target user (rootless podman):
      1. scripts/create-archbox.sh (skips an existing container)
      2. scripts/install_arch_packages.py inside archbox
      3. scripts/setup-steam.sh inside archbox
      4. `rustbooks install github` on the host, which builds the free Rust
         books from GitHub with archbox's mdbook (install_rust_books did
         the rustup ones). It runs here, while lingering keeps the user's
         podman session up.

    Full output goes to ARCHBOX_LOG_FILE. Returns (success, error, row).
    """
    for tool in ("distrobox", "podman"):
        if not shutil.which(tool):
            return False, f"{tool} is not installed", row

    stage = None
    lingered_before = is_lingering(username)
    errors = []
    try:
        try:
            enable_linger(username)
            if ensure_subids(username):
                # Existing podman storage must pick up the new id ranges.
                _run_logged(username, ["podman", "system", "migrate"], timeout=300)
            stage = stage_archbox_files(script_dir, username)
        except (subprocess.CalledProcessError, subprocess.TimeoutExpired,
                OSError, RuntimeError, KeyError) as e:
            log_error("archbox: preparing user session failed", e)
            return False, f"preparing user session failed: {e}", row

        enter = ["distrobox", "enter", "--no-tty", "archbox", "--"]
        steps = [
            ("Creating archbox container...",
             ["bash", str(stage / "scripts/create-archbox.sh")], 1800),
            ("Installing Arch packages in archbox...",
             # -u: unbuffered, so progress lines arrive as they happen.
             enter + ["python3", "-u", str(stage / "scripts/install_arch_packages.py")], 7200),
            ("Installing Steam in archbox...",
             enter + ["bash", str(stage / "scripts/setup-steam.sh")], 3600),
            ("Installing Rust books from GitHub...",
             ["rustbooks", "install", "github"], 3600),
        ]
        for i, (label, cmd, timeout) in enumerate(steps):
            tui.show_progress(row, label, success=None)
            tui.stdscr.refresh()
            try:
                _run_logged(
                    username, cmd, timeout,
                    on_progress=lambda msg: tui.show_message(row, 4, msg),
                )
                tui.show_progress(row, label, success=True)
                row += 1
            except (subprocess.CalledProcessError, subprocess.TimeoutExpired, OSError) as e:
                log_error(f"archbox: {label}", e, context=f"See {ARCHBOX_LOG_FILE}")
                tui.show_progress(row, label, success=False)
                row += 1
                errors.append(label.rstrip("."))
                if i == 0:
                    break  # no container, nothing else can run
    finally:
        if stage is not None:
            shutil.rmtree(stage, ignore_errors=True)
        if not lingered_before:
            disable_linger(username)
        give_log_to_user(username)

    if errors:
        return False, f"{'; '.join(errors)} failed (log: {ARCHBOX_LOG_FILE})", row
    return True, None, row
