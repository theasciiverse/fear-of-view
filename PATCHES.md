# Changes from upstream

This is the Asciiverse packaging of [Fear of View](https://mbays.sdf.org/fov/)
by Martin Bays (AGPL-3.0-or-later), built from upstream's `master` at
`2e3363a` (0.2.0.0, 8 August 2026; upstream publishes releases on Hackage
and its own page, not as git tags). Upstream is the `upstream` remote
(https://thegonz.net/~fov/fearOfView.git); the `asciiverse` branch carries
the changes below. `UPSTREAM.md` is the same list written for Martin.

The catalog builds the curses edition only (`-f curses -f -bear`): it plays
in the terminal it is started from. The game, its keys and its screen are
upstream's, unchanged; it is drawn in an area of about 60x20 and plays at
80x24 and up.

## Ours

- **The player's files in the state folder.** The game state (saved after
  every move) and the highscores went to `$XDG_DATA_HOME/fearOfView`. A new
  player's now go to `$XDG_STATE_HOME/fear-of-view`, else
  `~/.local/state/fear-of-view` (`%LOCALAPPDATA%\fear-of-view` on
  Windows). A folder made by an earlier version is still used, and
  `--statefile` still overrides the game state's path (`GameName.hs`,
  `Main.hs`, `HighscoreFile.hs`; the `directory` lower bound rises to
  1.3.7, the first with `XdgState`).

## Packaging

- `asciiverse/build.sh`: the release build. On Linux one static binary,
  glibc, ncursesw, gmp and the rest linked in, so players install nothing.
  Terminfo comes from the player's system, as for any curses program.
- `asciiverse/cc-static.sh`: the linker GHC uses for that build; it names
  ncursesw and tinfo again at the end, which a static link needs after
  hscurses.
- `.github/workflows/asciiverse-release.yml`: builds Linux x86-64 and
  ARM64 on Ubuntu 22.04 and macOS Intel and ARM with GHC 9.8.2, smoke-tests each binary, and
  attaches archives and SHA256SUMS to the release.
- macOS Intel and ARM (from the av.2 release on), each on its own
  runner (GHC builds no cross compilers), against the system's ncurses:
  `asciiverse/mac-ncurses-pc.sh` writes the `ncursesw.pc` the cabal file
  asks pkg-config for, pointing at `/usr/lib/libncurses` (wide characters
  included), so nothing from Homebrew is linked; the build fails if the
  binary links anything outside the system.
- Windows (tried 2026-12-22, not shipped): GHC 9.8.2 on windows-2025 with
  MSYS2's UCRT64 ncurses, static (`asciiverse/win-ncurses.sh`: the
  library under the names hscurses and the cabal file ask for, an
  `ncursesw.pc`, MSYS2's pkg-config, `cabal.project.local` so hscurses
  sees them, and the headers marked `NCURSES_STATIC`). hscurses then
  builds, but the link fails: MSYS2's current ncurses calls `fstat64` and
  other UCRT functions that the older mingw-w64 import libraries shipped
  inside GHC 9.8.2 do not have. Next: build ncurses (or PDCurses) from
  source with GHC's own bundled clang, or a newer GHC. GHC has no Windows
  ARM64 build, so ARM64 would run the x64 one.
- `asciiverse/smoke.py`: the smoke test (80x24, empty HOME, scratch
  `XDG_STATE_HOME`).
- `asciiverse/fear-of-view.toml`, `.md`, `.cast`: the catalog manifest,
  store page and 100x30 preview, drafts for `hub/catalog`.
- `.gitignore`: build folders.

## Not changed

- No session log: the game keeps its state after every move already, and a
  log would mean threading a handle through the UI monad, which is game
  code, not packaging.
