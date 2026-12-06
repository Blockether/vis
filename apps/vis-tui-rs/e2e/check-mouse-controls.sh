#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-controls.XXXXXX")}
mkdir -p "$out/bin"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Mouse PTY artifacts: %s\n' "$out"
for helper in pbcopy wl-copy xclip xsel clip.exe; do
  printf '#!/bin/sh\nexit 1\n' >"$out/bin/$helper"
  chmod +x "$out/bin/$helper"
done
unset TMUX STY
export PATH="$out/bin:$PATH" TUIDIFF_RAW_OUTPUT=1
for theme in dark light; do
  for surface in activity modal search; do
    export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-$surface.tuid"
    args=()
    if [[ "$surface" = search ]]; then
      args=('' --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa)
    fi
    for client in reference candidate; do
      e2e/"$client.sh" session "$theme" "$out/$theme-$surface-$client" ${args[@]+"${args[@]}"}
    done
    "$tuidiff" compare "$out/$theme-$surface-reference" "$out/$theme-$surface-candidate"
  done
  python3 - "$out" "$theme" <<'PYTHON'
import base64
import re
import sys
from pathlib import Path

root, theme = Path(sys.argv[1]), sys.argv[2]
def copies(client):
    raw = (root / f"{theme}-activity-{client}" / "terminal.raw").read_bytes()
    return [base64.b64decode(value) for value in re.findall(rb"\x1b\]52;c;([A-Za-z0-9+/=]+)\x07", raw)]

reference, candidate = copies("reference"), copies("candidate")
assert len(reference) == 1 and reference[0].startswith(b"ACTIVITY\n\nbash [succeeded]"), reference
assert reference == candidate, (reference, candidate)
print(f"{theme}: exact Activity clipboard payload ({len(reference[0])} bytes)")
PYTHON
done
