#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-native-graphics.XXXXXX")
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Native graphics artifacts: %s\n' "$out"
export TUIDIFF_WORKSPACE="$out/project" TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-terminal-graphics.tuid" TUIDIFF_RAW_OUTPUT=1
mkdir -p "$TUIDIFF_WORKSPACE"
python3 - "$TUIDIFF_WORKSPACE/picture.png" "$TUIDIFF_WORLD" <<'PYTHON'
import json
from pathlib import Path
import struct
import sys
import zlib


def chunk(kind, raw):
    return struct.pack(">I", len(raw)) + kind + raw + struct.pack(">I", zlib.crc32(kind + raw))


image, world = map(Path, sys.argv[1:])
width, height = 48, 28
pixels = b"".join(b"\0" + bytes([70 + row, 160, 220]) * width for row in range(height))
image.write_bytes(
    b"\x89PNG\r\n\x1a\n"
    + chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0))
    + chunk(b"IDAT", zlib.compress(pixels, level=0))
    + chunk(b"IEND", b"")
)
source = Path("e2e/worlds/session.json").read_text().replace(
    "/private/tmp/tuidiff-slice/project", str(image.parent)
)
data = json.loads(source)
answer = "The answer is **four**."
attachment = f"\n\n````vis-image\n[Image: picture.png 48x28]\n{image}\nimage/png\n48x28\n{image.stat().st_size} B\n````"
count = 0
for exchange in data["exchanges"]:
    if exchange["request"]["path"] == "/v1/sessions/0d3140a1-36fd-4e2f-a014-d0264ca9e0aa/transcript":
        response = exchange["response"]
        count += response["data"].count(answer)
        response["data"] = response["data"].replace(answer, answer + attachment.replace("\n", "\\n"))
assert count == 1, count
world.write_text(json.dumps(data))
PYTHON

# Do not inherit this host's terminal identity.
unset TMUX KITTY_WINDOW_ID GHOSTTY_RESOURCES_DIR WEZTERM_PANE WARP_SESSION_ID \
  WARP_TERMINAL_SESSION_UUID ITERM_SESSION_ID LC_TERMINAL LC_TERMINAL_VERSION STY \
  TERM_PROGRAM TERM_PROGRAM_VERSION TUIDIFF_TERM TUIDIFF_CELL_PIXELS

check() {
  local name=$1 protocol=$2
  shift 2
  local -a start=(session dark)
  local -a flags=("" --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa)
  env "$@" e2e/reference.sh "${start[@]}" "$out/$name/reference" "${flags[@]}"
  env "$@" e2e/candidate.sh "${start[@]}" "$out/$name/candidate" "${flags[@]}"
  "$tuidiff" compare "$out/$name/reference" "$out/$name/candidate"
  python3 - "$out/$name" "$protocol" <<'PYTHON'
from pathlib import Path
import base64
import re
import struct
import sys

path = Path(sys.argv[1])
protocol = sys.argv[2]
# Include each native command in full, and the cursor address immediately before it.
pattern = rb"(?:\x1b\[\d+;\d+H)?(?:\x1b_G.*?\x1b\\|\x1b\]1337;File=.*?(?:\x07|\x1b\\)|\x1bP[0-9;]*q.*?\x1b\\)"
captures = [(path / side / "terminal.raw").read_bytes() for side in ("reference", "candidate")]
expected, actual = [re.findall(pattern, capture, re.S) for capture in captures]
assert expected == actual, (path.name, list(map(len, expected)), list(map(len, actual)))
# Compare the cursor save and restore, and the grouping of native commands as well.
def graphics_frames(capture):
    return [frame for frame in re.findall(rb"\x1b7.*?\x1b8", capture, re.S)
            if re.search(pattern, frame, re.S)]

assert graphics_frames(captures[0]) == graphics_frames(captures[1]), path.name
raw = b"".join(actual)
if protocol == "kitty":
    assert raw.count(b"\x1b_Ga=t,") == 2 and raw.count(b"\x1b_Ga=p,") == 2
    assert raw.count(b"\x1b_Ga=d,") == 1 and b",c=24,r=7" in raw and b",c=21,r=6" in raw
    images = re.findall(rb"\x1b_Ga=t,[^;]*;([A-Za-z0-9+/=]+)", raw)
    dims = [struct.unpack(">II", base64.b64decode(image)[16:24]) for image in images]
    assert dims == ([(48, 18), (48, 17)] if path.name == "cell-pixels" else [(48, 28), (48, 27)]), dims
elif protocol == "iterm2":
    assert raw.count(b"\x1b]1337;File=") == 2
else:
    assert protocol == "none" and raw == b""
if protocol != "none":
    for side in ("reference", "candidate"):
        capture = (path / side / "terminal.raw").read_bytes()
        assert b"\x1b[16t\x1b[14t\x1b[18t" in capture
(path / "graphics.raw").write_bytes(raw)
print(f"{path.name}: {len(actual)} native commands, {len(raw)} raw bytes match")
PYTHON
}

if (($# == 0)); then
  set -- kitty iterm2 iterm2-kitty sixel-term tmux cell-pixels
fi
for name in "$@"; do
    case "$name" in
      kitty) check kitty kitty TERM_PROGRAM=kitty ;;
      iterm2) check iterm2 iterm2 TERM_PROGRAM=iTerm.app TERM_PROGRAM_VERSION=3.5.0 ;;
      iterm2-kitty) check iterm2-kitty kitty TERM_PROGRAM=iTerm.app TERM_PROGRAM_VERSION=3.6.0 ;;
      sixel-term) check sixel-term none TUIDIFF_TERM=xterm-sixel ;;
      tmux) check tmux none TERM_PROGRAM=kitty TMUX=fixture ;;
      cell-pixels) check cell-pixels kitty TERM_PROGRAM=kitty TUIDIFF_CELL_PIXELS=12x15 ;;
      *) printf 'Unknown probe: %s\n' "$name" >&2; exit 2 ;;
    esac
done
if [[ -f "$out/kitty/graphics.raw" && -f "$out/cell-pixels/graphics.raw" ]]; then
  if cmp -s "$out/kitty/graphics.raw" "$out/cell-pixels/graphics.raw"; then
    printf 'The reported cell size did not change the prepared PNG.\n' >&2
    exit 1
  fi
fi
