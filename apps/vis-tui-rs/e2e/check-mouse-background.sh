#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-background.XXXXXX")}
mkdir -p "$out/bin"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
world=${TUIDIFF_WORLD:-e2e/worlds/team-dock.json}
printf 'Background PTY artifacts: %s\n' "$out"
for helper in pbcopy wl-copy xclip xsel clip.exe; do
  printf '#!/bin/sh\nexit 1\n' >"$out/bin/$helper"
  chmod +x "$out/bin/$helper"
done
unset TMUX STY
export PATH="$out/bin:$PATH" TUIDIFF_RAW_OUTPUT=1
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-background.tuid"
stop_replay() {
  if [[ -n ${server:-} ]]; then
    kill "$server" 2>/dev/null || true
    wait "$server" 2>/dev/null || true
  fi
}
trap stop_replay EXIT
for theme in dark light; do
  for client in reference candidate; do
    folder="$out/$theme-$client"
    mkdir -p "$folder"
    "$tuidiff" gateway replay "$world" --port 0 --timing >"$folder/server.log" 2>&1 &
    server=$!
    gateway=''
    for ((i=0; i<100; i++)); do
      if [[ -s "$folder/server.log" ]] && read -r marker gateway <"$folder/server.log" && [[ "$marker" = Gateway: ]]; then break; fi
      gateway=''
      kill -0 "$server" 2>/dev/null || break
      sleep .05
    done
    [[ -n "$gateway" ]] || { cat "$folder/server.log" >&2; exit 1; }
    e2e/"$client.sh" session "$theme" "$folder" "$gateway" --session-id a43e2fd6-ecf0-4202-8aca-dbfc0e447496
    stop_replay
    server=''
    python3 - "$folder" <<'PYTHON'
import sys
from pathlib import Path

folder = Path(sys.argv[1])
assert b"\x1b]52;" not in (folder / "terminal.raw").read_bytes(), "The covered ID was copied"
assert "Background · 2" in (folder / "background-release-only.txt").read_text()
assert "Background · 2" not in (folder / "background-dismissed.txt").read_text()
PYTHON
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
