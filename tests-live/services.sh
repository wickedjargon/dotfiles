#!/bin/sh

# Verify: systemd services (keyd, syncthing) and user systemd service files.
# Also verifies Tor Browser installation.

TARGET_USER="$1"
if [ -z "$TARGET_USER" ]; then
    echo "Usage: $0 <username>"
    exit 1
fi

SCRIPT_DIR="$(cd "$(dirname "$0")/.." >/dev/null 2>&1 && pwd)"
HOME_DIR="/home/$TARGET_USER"
FAILED=0

# ── Tor Browser ──────────────────────────────────────────────────

echo "Testing Tor Browser..."

if [ -f "$SCRIPT_DIR/scripts/install-debian-tor-browser.sh" ]; then
    tor_dir="$HOME_DIR/.local/src/tor-browser"

    if [ ! -d "$tor_dir" ]; then
        echo "  [FAIL] Tor Browser directory missing: $tor_dir"
        FAILED=1
    else
        owner=$(stat -c '%U' "$tor_dir")
        if [ "$owner" != "$TARGET_USER" ]; then
            echo "  [FAIL] $tor_dir owned by $owner instead of $TARGET_USER"
            FAILED=1
        fi

        if [ ! -f "$tor_dir/Browser/start-tor-browser" ]; then
            echo "  [FAIL] Tor Browser executable missing"
            FAILED=1
        fi

        # The command is the overlay's wrapper, in scripts and not in bin.
        if [ ! -x "$HOME_DIR/.local/scripts/tor-browser" ]; then
            echo "  [FAIL] tor-browser not in ~/.local/scripts/"
            FAILED=1
        fi
        if [ -e "$HOME_DIR/.local/bin/tor-browser" ] || \
           [ -L "$HOME_DIR/.local/bin/tor-browser" ]; then
            echo "  [FAIL] tor-browser is in ~/.local/bin/ too"
            FAILED=1
        fi
    fi
fi

# ── System services ─────────────────────────────────────────────

echo "Testing system services..."

if command -v systemctl >/dev/null 2>&1 && systemctl is-system-running >/dev/null 2>&1; then
    # keyd
    if dpkg-query -W -f='${Status}' keyd 2>/dev/null | grep -q "install ok installed"; then
        if ! systemctl is-enabled keyd >/dev/null 2>&1; then
            echo "  [FAIL] keyd service not enabled"
            FAILED=1
        fi
        if ! systemctl is-active keyd >/dev/null 2>&1; then
            echo "  [FAIL] keyd service not active"
            FAILED=1
        fi
    fi

    # Focus console: kmscon on tty2 only, tty1 left to the plain console
    if ! dpkg-query -W -f='${Status}' kmscon 2>/dev/null | grep -q "install ok installed"; then
        echo "  [FAIL] kmscon not installed"
        FAILED=1
    elif ! systemctl is-enabled kmsconvt@tty2.service >/dev/null 2>&1; then
        echo "  [FAIL] kmsconvt@tty2.service not enabled"
        FAILED=1
    fi
    if systemctl is-enabled kmsconvt@tty1.service >/dev/null 2>&1; then
        echo "  [FAIL] kmscon is enabled on tty1, which must stay a plain console"
        FAILED=1
    fi

fi

# ── syncthing (user service) ────────────────────────────────────

echo "Testing syncthing user service..."

if [ -f /usr/lib/systemd/user/syncthing.service ]; then
    link="$HOME_DIR/.config/systemd/user/default.target.wants/syncthing.service"
    if [ "$(readlink "$link")" != /usr/lib/systemd/user/syncthing.service ]; then
        echo "  [FAIL] syncthing user service not enabled ($link)"
        FAILED=1
    fi
else
    echo "  [FAIL] syncthing not installed"
    FAILED=1
fi

# ── User systemd services ───────────────────────────────────────

echo "Testing user systemd services..."

user_systemd_dir="$HOME_DIR/.config/systemd/user"
if [ -d "$user_systemd_dir" ]; then
    fail_flag=$(mktemp)
    echo 0 > "$fail_flag"

    find "$user_systemd_dir" -type f -name "*.service" | while read -r svc; do
        owner=$(stat -c '%U' "$svc")
        if [ "$owner" != "$TARGET_USER" ]; then
            echo "  [FAIL] $(basename "$svc") owned by $owner instead of $TARGET_USER"
            echo 1 > "$fail_flag"
        fi
    done

    svc_failed=$(cat "$fail_flag")
    rm -f "$fail_flag"
    [ "$svc_failed" -eq 1 ] && FAILED=1
fi

[ $FAILED -eq 1 ] && exit 1
echo "Services verified."
exit 0
