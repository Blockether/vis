#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-transcript.XXXXXX")}
mkdir -p "$out/bin"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Mouse PTY artifacts: %s\n' "$out"
# Disable system clipboard writes. Compare the actual OSC 52 payload on the PTY.
for helper in pbcopy wl-copy xclip xsel clip.exe; do
  printf '#!/bin/sh\nexit 1\n' >"$out/bin/$helper"
  chmod +x "$out/bin/$helper"
done
unset TMUX STY
export PATH="$out/bin:$PATH" TUIDIFF_RAW_OUTPUT=1
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-transcript.tuid"
for theme in dark light; do
  for client in reference candidate; do
    e2e/"$client.sh" session "$theme" "$out/$theme-$client" '' \
      --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
  python3 - "$out" "$theme" <<'PYTHON'
import base64
import re
import sys
from pathlib import Path

root, theme = Path(sys.argv[1]), sys.argv[2]
def copies(client):
    raw = (root / f"{theme}-{client}" / "terminal.raw").read_bytes()
    return [base64.b64decode(value) for value in re.findall(rb"\x1b\]52;c;([A-Za-z0-9+/=]+)\x07", raw)]

reference, candidate = copies("reference"), copies("candidate")
id_copy = b"vis_session_id#0d3140a1-36fd-4e2f-a014-d0264ca9e0aa"
assert reference[:3] == [b"Show the sample result.", id_copy, id_copy], reference
assert reference == candidate, (reference, candidate)
print(f"{theme}: {len(reference)} exact clipboard payloads")
PYTHON
done
