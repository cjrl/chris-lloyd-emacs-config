#!/usr/bin/env bash
# Build Emacs 30 with xwidgets, so the Lean infoview (M-x lean4-infoview-open)
# shows inside Emacs.  Installs into ~/.local (no sudo); the existing
# /usr/local Emacs stays as a fallback.
#
# Emacs 30 refuses WebKitGTK >= 2.41.92 (they abort with hardware
# acceleration in xwidgets' off-screen windows).  Upstream fixed this on
# master in 4e855f90d1 ("xwidgets: re-enable with newer webkit2gtk",
# bug#80728); the patch next to this script is that commit.  The build
# happens in a git worktree (~/src/emacs-xwidgets), so ~/src/emacs is left
# as it is.
#
# Needs these development packages (the only step needing sudo):
#   sudo apt install libwebkit2gtk-4.1-dev libgtk-3-dev libglib2.0-dev \
#     libcairo2-dev libharfbuzz-dev librsvg2-dev libselinux-dev libseccomp-dev
#
# Usage: scripts/rebuild-emacs-xwidgets.sh
set -euo pipefail

SRC=$HOME/src/emacs
BUILD=$HOME/src/emacs-xwidgets
PREFIX=$HOME/.local
HERE=$(cd "$(dirname "$0")" && pwd)
PATCH="$HERE/xwidgets-newer-webkit.patch"
OLD_EMACS=/usr/local/bin/emacs

if [ ! -d "$BUILD" ]; then
    git -C "$SRC" worktree add --detach "$BUILD" HEAD
fi
cd "$BUILD"
if git apply --reverse --check "$PATCH" 2>/dev/null; then
    echo "== Patch already applied"
else
    git apply "$PATCH"
fi
[ -x configure ] || ./autogen.sh

echo "== Configuring (defaults, as before, plus xwidgets) into $PREFIX"
./configure --prefix="$PREFIX" --with-xwidgets

echo "== Building"
make -j"$(nproc)"

echo "== Checking the new binary"
features() { "$1" -Q --batch --eval '(princ system-configuration-features)'; }
old=$(features "$OLD_EMACS" | tr ' ' '\n' | sort)
new=$(features ./src/emacs | tr ' ' '\n' | sort)
lost=$(comm -23 <(echo "$old") <(echo "$new"))
if [ -n "$lost" ]; then
    echo "The new build lacks features the current Emacs has: $lost" >&2
    echo "Install their development packages and run this again. Not installing." >&2
    exit 1
fi
./src/emacs -Q --batch --eval '(kill-emacs (if (featurep (quote xwidget-internal)) 0 1))' \
    || { echo "No xwidgets in the new build; see configure's output. Not installing." >&2; exit 1; }
echo "Features: all of the current ones, plus xwidgets."

echo "== Installing into $PREFIX"
make install

echo "Done: $PREFIX/bin/emacs.  Restart Emacs to use it."
