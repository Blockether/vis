#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-cli-environment.XXXXXX")
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'CLI environment artifacts: %s\n' "$out"
export TUIDIFF_WORKSPACE="$out/project" TUIDIFF_GATEWAY_ENV=1 TUIDIFF_RAW_OUTPUT=1
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-cli-startup.tuid" TUIDIFF_NO_COLOR_REPLY=1
unset TMUX STY COLORFGBG SSH_CONNECTION SSH_TTY SSH_CLIENT VIS_TUI_FORWARD_TOKEN

check() {
  local name=$1 fg=$2 mux=$3
  shift 3
  for client in reference candidate; do
    SSH_CLIENT='192.0.2.1 22 443' COLORFGBG="$fg" TMUX="$mux" \
      TUIDIFF_VIS_HOME="$out/$name/$client-home" "e2e/$client.sh" session light \
      "$out/$name/$client" '' --session-id c55b6250-1526-4b99-88a5-45eb99d89f51 "$@"
  done
  "$tuidiff" compare "$out/$name/reference" "$out/$name/candidate"
  python3 - "$out/$name" "$fg" "$mux" <<'PYTHON'
from pathlib import Path
import json
import sys

path, hint, tmux = Path(sys.argv[1]), *sys.argv[2:]
for client in ("reference", "candidate"):
    logs = list((path / f"{client}-home" / "logs").glob("*tui*.log"))
    assert len(logs) == 1, (client, logs)
    log = logs[0].read_text()
    raw = (path / client / "terminal.raw").read_bytes()
    assert b"\x1b]11;?" in raw, (client, path.name)
    if tmux:
        assert b"\x1b]11;rgb:" not in raw and b"\x1b]12;rgb:" not in raw, (client, path.name)
    grid = json.loads((path / client / "startup.json").read_text())
    ink = "#0f1117" if hint == "15;0" else "#faf3eb"
    assert any(style.get("bg") == ink for style in grid["styles"]), (client, path.name, ink)
    if client == "candidate":
        assert "Start terminal client" in log and "Restore terminal modes" in log
        assert ("Update visible state" in log) == (path.name != "quiet"), path.name
PYTHON
}

check quiet '' ''
check debug '15;0' '' --debug
check verbose '15;0' mux --verbose
check short '15;0' '' -v
