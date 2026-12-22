#!/bin/sh
# The release build of Fear of View's curses edition, into stage/ with the
# licence and readme.
#   Linux: one static binary (glibc, ncursesw, gmp and the rest linked in,
#       through asciiverse/cc-static.sh)
#   macOS: GHC's own link against the system's ncurses
#       (asciiverse/mac-ncurses-pc.sh)
#   Windows: not yet (PATCHES.md says what was tried)
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
FLAGS="-f curses -f -bear"
jobs=${JOBS:-4}
case "$(uname -s)" in
  Linux)
    cabal build -j"$jobs" --builddir=dist-static $FLAGS \
      --ghc-options="-pgml $root/asciiverse/cc-static.sh -optl-static -optl-pthread" \
      exe:fearOfView ;;
  Darwin)
    sh asciiverse/mac-ncurses-pc.sh
    PKG_CONFIG_PATH="$root/av-build/pkgconfig" \
    cabal build -j"$jobs" --builddir=dist-static $FLAGS exe:fearOfView ;;
  *) echo "build.sh: no Windows build yet (PATCHES.md)" >&2; exit 1 ;;
esac
rm -rf stage
mkdir -p stage
cp "$(cabal list-bin --builddir=dist-static $FLAGS exe:fearOfView)" stage/
for b in stage/fearOfView stage/fearOfView.exe; do [ -f "$b" ] && command -v strip >/dev/null && strip "$b"; done; true
cp COPYING README.md CHANGELOG.md stage/
if [ "$(uname -s)" = Darwin ]; then
  otool -L stage/fearOfView
  if otool -L stage/fearOfView | tail -n +2 | grep -v -E "^\s*/(usr/lib|System/Library)/"; then
    echo "fearOfView links a library outside the system" >&2; exit 1
  fi
fi
ls -l stage
