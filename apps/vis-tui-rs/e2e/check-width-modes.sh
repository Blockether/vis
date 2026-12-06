#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-width.XXXXXX")
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Width mode artifacts: %s\n' "$out"
requested=" $* "
export TUIDIFF_WORKSPACE="$out/project" TUIDIFF_COLORTERM= TUIDIFF_RAW_OUTPUT=1 TERM_PROGRAM=unknown
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-terminal-width-modes.tuid"
unset SSH_CONNECTION SSH_CLIENT SSH_TTY MOSH_CONNECTION TMUX STY ALACRITTY_LOG ALACRITTY_SOCKET \
  ZELLIJ ZELLIJ_SESSION_NAME ZELLIJ_PANE_ID TERMUX_VERSION VHS_RECORD \
  OPENTUI_FORCE_WCWIDTH OPENTUI_FORCE_UNICODE OPENTUI_FORCE_NOZWJ OPENTUI_FORCE_EXPLICIT_WIDTH

check() {
  local mode=$1
  shift
  if [[ $requested != "  " && $requested != *" $mode "* ]]; then return 0; fi
  for client in reference candidate; do
    env "$@" "e2e/$client.sh" session dark "$out/$mode/$client"
  done
  if [[ $mode != explicit && $mode != explicit-wcwidth ]]; then
    "$tuidiff" compare "$out/$mode/reference" "$out/$mode/candidate"
  fi
  python3 - "$out/$mode" <<'PYTHON'
from pathlib import Path
import re
import sys

path = Path(sys.argv[1])
for client in ("reference", "candidate"):
    raw = (path / client / "terminal.raw").read_bytes()
    assert b"\x1b[>0q" in raw and b"\x1b[?2027$p" in raw, (path, client, "width query")
    unicode = path.name in ("default", "unicode")
    assert (b"\x1b[?2027h" in raw) == unicode, (path, client, "Unicode mode")
    sgr = re.findall(rb"\x1b\[([0-9;]*)m", raw)
    for mode in (b"38;2", b"48;2"):
        pattern = rb"(?:^|;)" + mode + rb"(?:;[0-9]{1,3}){3}(?:;|$)"
        assert any(re.search(pattern, params) for params in sgr), (path, client, mode)
    osc = b"\x1b]66;"
    if path.name.startswith("explicit"):
        assert osc + b"w=1; \x1b\\" in raw and osc + b"s=2; \x1b\\" in raw, (path, client)
        smile_width = 1 if path.name == "explicit-wcwidth" else 2
        for width, glyph in ((2, "中"), (1, "é"), (smile_width, "☺️"), (2, "👩‍💻")):
            record = f"\x1b]66;w={width};{glyph}\x1b\\".encode()
            assert record in raw, (path, client, width, glyph)
    else:
        assert osc not in raw, (path, client, "disabled OSC 66")
PYTHON
  printf '%s: width commands and RGB checked\n' "$mode"
}

check default OPENTUI_FORCE_EXPLICIT_WIDTH=false
check wcwidth OPENTUI_FORCE_EXPLICIT_WIDTH=0 OPENTUI_FORCE_WCWIDTH=0
check unicode OPENTUI_FORCE_EXPLICIT_WIDTH=0 OPENTUI_FORCE_WCWIDTH=1 OPENTUI_FORCE_UNICODE=0
check nozwj OPENTUI_FORCE_EXPLICIT_WIDTH=0 OPENTUI_FORCE_WCWIDTH=1 OPENTUI_FORCE_UNICODE=1 OPENTUI_FORCE_NOZWJ=0
# The emulator has no OSC 66 support. Check the full payloads, not an emulated grid.
check explicit OPENTUI_FORCE_EXPLICIT_WIDTH=true
check explicit-wcwidth OPENTUI_FORCE_EXPLICIT_WIDTH=1 OPENTUI_FORCE_WCWIDTH=1
