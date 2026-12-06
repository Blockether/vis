#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-graphics.XXXXXX")
out=$(cd -- "$out" && pwd -P)
printf 'Graphics PTY artifacts: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
probe=${GRAPHICS_PROBE_BIN:-$PWD/target/debug/examples/graphics_probe}
classpath=$(cd ../vis-tui && clojure -Spath)

# Generate a small PNG with an uncompressed IDAT. Its original bytes straddle
# the Kitty upload chunk boundary. Both clients must transmit those exact bytes.
python3 - "$out/picture.png" <<'PY'
import struct
import sys
import zlib
from pathlib import Path


def chunk(kind, raw):
    return struct.pack(">I", len(raw)) + kind + raw + struct.pack(">I", zlib.crc32(kind + raw))


width, height = 37, 43
rows = b"".join(b"\0" + bytes([70 + row, 160, 220]) * width for row in range(height))
Path(sys.argv[1]).write_bytes(
    b"\x89PNG\r\n\x1a\n"
    + chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0))
    + chunk(b"IDAT", zlib.compress(rows, level=0))
    + chunk(b"IEND", b"")
)
PY

# Do not inherit this host's terminal identity.
unset TMUX KITTY_WINDOW_ID GHOSTTY_RESOURCES_DIR WEZTERM_PANE WARP_SESSION_ID \
  WARP_TERMINAL_SESSION_UUID ITERM_SESSION_ID LC_TERMINAL LC_TERMINAL_VERSION

check() {
  local name=$1 expected=$2
  shift 2
  local -a term_args=()
  while (($#)); do term_args+=(--env "$1"); shift; done
  mkdir -p "$out/$name"
  local -a args=(run --cols 80 --rows 24 --script "$PWD/e2e/scenarios/graphics-probe.tuid" \
    --out "$out/$name" "${term_args[@]}")
  (
    cd ../vis-tui
    "$tuidiff" "${args[@]}" --cwd "$PWD" --raw "$out/$name/reference.raw" -- \
      /bin/sh -c 'err=$1; shift; exec "$@" 2>"$err"' sh "$out/$name/reference.log" \
      java -XX:TieredStopAtLevel=1 --enable-native-access=ALL-UNNAMED -cp "$classpath" \
      clojure.main ../vis-tui-rs/e2e/graphics-probe.clj "$out/picture.png"
  )
  "$tuidiff" "${args[@]}" --raw "$out/$name/candidate.raw" -- "$probe" "$out/picture.png"
  cmp "$out/$name/reference.raw" "$out/$name/candidate.raw"
  python3 - "$out/$name/candidate.raw" "$expected" <<'PY'
from pathlib import Path
import sys

raw = Path(sys.argv[1]).read_bytes()
protocol = sys.argv[2]
if protocol == "kitty":
    assert raw.count(b"\x1b_Ga=t,") == 1 and raw.count(b"\x1b_Ga=p,") == 2
    assert raw.count(b"\x1b_Ga=d,") == 1 and b",y=11,w=37,h=32" in raw
elif protocol == "iterm2":
    assert raw.count(b"\x1b]1337;File=") == 2
else:
    assert protocol == "none" and raw == b""
print(f"{Path(sys.argv[1]).parent.name}: {len(raw)} raw bytes match")
PY
}

check kitty kitty TERM_PROGRAM=kitty
check iterm2 iterm2 TERM_PROGRAM=iTerm.app TERM_PROGRAM_VERSION=3.5.0
check iterm2-kitty kitty TERM_PROGRAM=iTerm.app TERM_PROGRAM_VERSION=3.6.0
check tmux none TERM_PROGRAM=kitty TMUX=fixture
check sixel-term none TERM_PROGRAM= TERM=xterm-sixel
