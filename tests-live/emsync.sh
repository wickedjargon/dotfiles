#!/bin/sh

# Verify: emsync still understands straight.el. emsync reads straight.el's
# internal build cache (which package needs which) for its status, clean and
# rebuild; this catches a straight.el update that changed that format.
# Skipped until the packages are installed (emsync install).

TARGET_USER="$1"
if [ -z "$TARGET_USER" ]; then
    echo "Usage: $0 <username>"
    exit 1
fi

HOME_DIR="/home/$TARGET_USER"
EMACS_DIR="$HOME_DIR/.config/emacs"
EL="$HOME_DIR/.local/share/emsync/emsync.el"
FAILED=0

as_user() {
    runuser -u "$TARGET_USER" -- env HOME="$HOME_DIR" "$@"
}

echo "Testing emsync..."

if [ ! -d "$EMACS_DIR/straight/repos/straight.el" ]; then
    echo "  [SKIP] straight.el not installed yet (run: emsync install)"
    exit 0
fi

if ! as_user "$HOME_DIR/.local/bin/emsync" >/dev/null 2>&1; then
    echo "  [FAIL] emsync (status) failed: run it to see the error"
    FAILED=1
fi

# The build cache as emsync.el reports it: repos and dependencies must be
# names (org-elpa has no repo), and some packages must have dependencies
# (none at all means emsync no longer finds them).
problems=$(as_user emacs --batch --init-directory "$EMACS_DIR" -l "$EL" \
        -f emsync-main state 2>/dev/null | python3 -c '
import json, sys
state = None
for line in sys.stdin:
    kind, _, rest = line.rstrip("\n").partition("\t")
    if kind == "json":
        state = json.loads(rest)
if state is None:
    sys.exit("emsync.el state printed nothing")
builds = state["builds"]
bad = [p for p, b in builds.items()
       if not isinstance(b.get("repo"), (str, type(None)))
       or not all(isinstance(d, str) for d in b.get("deps", []))]
if bad:
    sys.exit("unexpected build cache entries: " + " ".join(sorted(bad)[:10]))
if not any(b["deps"] for b in builds.values()):
    sys.exit("no package has dependencies: the build cache format changed")
missing = [p for p in state["declared"] if p not in builds]
if missing:
    sys.exit("declared but not built: " + " ".join(missing))
' 2>&1)
if [ -n "$problems" ]; then
    echo "  [FAIL] $problems"
    FAILED=1
else
    echo "  [OK] straight.el build cache readable"
fi

exit $FAILED
