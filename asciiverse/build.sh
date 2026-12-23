#!/bin/sh
# The release build of Fear of View's curses edition, into stage/ with the
# licence and readme.
#   Linux: one static binary (glibc, ncursesw, gmp and the rest linked in,
#       through asciiverse/cc-static.sh)
#   macOS: GHC's own link against the system's ncurses
#       (asciiverse/mac-ncurses-pc.sh)
#   Windows (x64; GHC has no Windows ARM64): fearOfView.exe with MSYS2's
#       UCRT64 ncurses linked in (asciiverse/win-ncurses.sh)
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
  *)
    sh asciiverse/win-ncurses.sh
    PATH="$root/av-build/ncurses/bin:$PATH" PKG_CONFIG_PATH="$root/av-build/ncurses/pkgconfig" \
    cabal build -j"$jobs" --builddir=dist-static $FLAGS exe:fearOfView ;;
esac
rm -rf stage
mkdir -p stage
cp "$(cabal list-bin --builddir=dist-static $FLAGS exe:fearOfView)" stage/
# the .exe first: Windows shells answer [ -f stage/fearOfView ] for it too
for b in stage/fearOfView.exe stage/fearOfView; do
  if [ -f "$b" ]; then command -v strip >/dev/null && strip "$b"; break; fi
done
cp COPYING README.md CHANGELOG.md stage/
if [ "$(uname -s)" = Darwin ]; then
  otool -L stage/fearOfView
  if otool -L stage/fearOfView | tail -n +2 | grep -v -E "^\s*/(usr/lib|System/Library)/"; then
    echo "fearOfView links a library outside the system" >&2; exit 1
  fi
fi
ls -l stage
