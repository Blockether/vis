#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-paste-preview.XXXXXX")}
mkdir -p "$out/bin"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Paste preview PTY artifacts: %s\n' "$out"
export TUIDIFF_WORLD="$out/world.json" TUIDIFF_RAW_OUTPUT=1
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-paste-preview.tuid"
session=0d3140a1-36fd-4e2f-a014-d0264ca9e0aa
python3 - "$TUIDIFF_WORLD" "$session" <<'PYTHON'
import json
from pathlib import Path
import sys

world = json.loads(Path("e2e/worlds/session.json").read_text())
exchange, = (row for row in world["exchanges"]
             if row["request"]["path"] == f"/v1/sessions/{sys.argv[2]}/transcript")
data = json.loads(exchange["response"]["data"])
turn, = data["turns"]
# Saved transcript responses carry the display text in the request field.
turn["request"] = (
    "\n````vis-paste\n[Pasted #1: 2 lines, 37B]\nAlpha\n[Pasted #2: 1 line, 90B] $\\path\n````\n and "
    "\n````vis-paste\n[Pasted #2: 1 line, 90B]\n"
    "Monday Tuesday Wednesday Thursday Friday Saturday Sunday Monday Tuesday Wednesday Thursday\n````\n"
)
exchange["response"]["data"] = json.dumps(data)
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON

# Compare the terminal payload without writing to the desktop clipboard.
for helper in pbcopy wl-copy xclip xsel clip.exe; do
  printf '#!/bin/sh\nexit 1\n' >"$out/bin/$helper"
  chmod +x "$out/bin/$helper"
done
unset TMUX STY
export PATH="$out/bin:$PATH"
for theme in dark light; do
  for client in reference candidate; do
    e2e/"$client.sh" session "$theme" "$out/$theme-$client" '' --session-id "$session"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
  python3 - "$out" "$theme" <<'PYTHON'
import base64
import re
import sys
from pathlib import Path

root, theme = Path(sys.argv[1]), sys.argv[2]
for client in ("reference", "candidate"):
    raw = (root / f"{theme}-{client}" / "terminal.raw").read_bytes()
    copies = [base64.b64decode(value) for value in re.findall(rb"\x1b\]52;c;([A-Za-z0-9+/=]+)\x07", raw)]
    assert copies == [b"Alpha\n[Pasted #2: 1 line, 90B] $\\path\n"], (client, copies)
print(f"{theme}: exact paste clipboard payload")
PYTHON
done
