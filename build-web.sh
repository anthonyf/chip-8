#!/bin/sh
# Build the browser emulator and its pages into a directory (default:
# build/web). A relative directory is taken from this one.
# CLYSM is a checkout of https://github.com/cxxxr/clysm (default: ../clysm).
# LUMEN is a checkout of https://github.com/anthonyf/lumen (default: ../lumen).
set -e
cd "$(dirname "$0")"
CLYSM=${CLYSM:-../clysm}
if [ ! -x "$CLYSM/bin/clysm" ]; then
  echo "No Clysm at $CLYSM. Set CLYSM to your checkout of it." >&2
  exit 1
fi
LUMEN=${LUMEN:-../lumen}
if [ ! -f "$LUMEN/lumen.asd" ]; then
  echo "No lumen at $LUMEN. Set LUMEN to your checkout of it." >&2
  exit 1
fi
LUMEN=$(cd "$LUMEN" && pwd)             # Clysm needs the whole path
out=${1:-build/web}
mkdir -p "$out/host/web" "$out/roms"
out=$(cd "$out" && pwd)
# Clysm's one-file-per-system cache can fail with "package LUMEN/WEB not
# found" when nothing has changed since the last build. Compile file by file
# instead.
export CLYSM_SYSTEM_FASLS=0
# Clysm's compiled files remember the program they were first built for, and
# fail in another with "package CHIP8/GAME not found". So what is built here
# keeps its own.
export XDG_CACHE_HOME="$PWD/build/cache/chip8"
# Without flock (macOS), Clysm's launcher waits for a build slot by starting
# itself again, for ever. Saying that we hold the slot skips the wait.
command -v flock > /dev/null 2>&1 || export CLYSM_SLOTS_HELD=compile
"$CLYSM/bin/clysm" build --asd "$LUMEN/lumen.asd" --asd "$PWD/chip8.asd" \
  --system chip8/web --shake --eval '(chip8/web:main)' -o "$out/chip8.wasm"
# The same with the XO-Lisp compiler, for the page that has a program
# written in it. It is a module of its own, so that a page that only plays
# has no compiler to fetch.
"$CLYSM/bin/clysm" build --asd "$LUMEN/lumen.asd" --asd "$PWD/chip8.asd" \
  --system chip8/web-editor --shake --eval '(chip8/web-editor:main)' \
  -o "$out/editor.wasm"
cp "$CLYSM/host/common.mjs" "$CLYSM/host/jsffi.mjs" "$out/host/"
cp "$CLYSM/host/web/clysm.mjs" "$out/host/web/"
cp web/index.html web/play.html web/edit.html web/xo-lisp-mode.js "$out/"
# The page's editor, which is someone else's: see its README.
mkdir -p "$out/vendor/codemirror"
cp web/vendor/codemirror/*.js web/vendor/codemirror/*.css \
   web/vendor/codemirror/LICENSE "$out/vendor/codemirror/"
# The example programs, for the page to show as they are written.
mkdir -p "$out/examples"
cp examples/*.lisp "$out/examples/"
mkdir -p "$out/shots"
cp web/shots/*.png "$out/shots/"
cp roms/*.ch8 "$out/roms/"
mkdir -p "$out/roms/xo-chip"
cp roms/xo-chip/*.ch8 roms/xo-chip/programs.json "$out/roms/xo-chip/"
echo "Built $out. Try: python3 -m http.server -d $out"
