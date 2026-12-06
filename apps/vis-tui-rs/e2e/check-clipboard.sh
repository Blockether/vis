#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-clipboard.XXXXXX")
out=$(cd -- "$out" && pwd -P)
printf 'Clipboard PTY artifacts: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
probe=${CLIPBOARD_PROBE_BIN:-$PWD/target/debug/examples/clipboard_probe}
classpath=$(cd ../vis-tui && clojure -Spath)
java=$(command -v java)
mkdir -p "$out/bin"
unset TMUX STY

# Isolate the helper search. None of the test copies touch the desktop clipboard.
for helper in pbcopy wl-copy xclip xsel clip.exe; do
  cat >"$out/bin/$helper" <<'SH'
#!/bin/sh
name=${0##*/}
printf '%s %s\n' "$name" "$*" >>"$COPY_LOG"
if [ "$name" = "$COPY_WINNER" ]; then
  /bin/cat >>"$COPY_LOG.bytes"
  exit 0
fi
exit 1
SH
  chmod +x "$out/bin/$helper"
done
text='Vis Clipboard: déjà vu; 1234567890 ABCDEFGHIJKLMNOPQRSTUVWXYZ 1234567890 abcdefghijklmnopqrstuvwxyz.'

check() {
  local name=$1 winner=$2
  shift 2
  local dest="$out/$name"
  mkdir -p "$dest"
  local -a term_args=()
  while (($#)); do term_args+=(--env "$1"); shift; done
  local -a args=(run --cols 80 --rows 24 --script "$PWD/e2e/scenarios/probe-exit.tuid" \
    --out "$dest" --env "PATH=$out/bin" --env "COPY_WINNER=$winner" "${term_args[@]}")
  (
    cd ../vis-tui
    "$tuidiff" "${args[@]}" --cwd "$PWD" --env "COPY_LOG=$dest/reference.helpers" \
      --env "VIS_HOME=$dest/reference-home" --raw "$dest/reference.raw" -- \
      /bin/sh -c 'err=$1; shift; exec "$@" >"$err" 2>&1' sh "$dest/reference.log" \
      "$java" -XX:TieredStopAtLevel=1 --enable-native-access=ALL-UNNAMED -cp "$classpath" \
      clojure.main ../vis-tui-rs/e2e/clipboard-probe.clj "$text"
  )
  "$tuidiff" "${args[@]}" --env "COPY_LOG=$dest/candidate.helpers" \
    --raw "$dest/candidate.raw" -- "$probe" "$text"
  cmp "$dest/reference.helpers" "$dest/candidate.helpers"
  if [[ -n "$winner" ]]; then
    cmp "$dest/reference.helpers.bytes" "$dest/candidate.helpers.bytes"
  fi
  python3 - "$dest" "$name" "$text" <<'PY'
import base64
from pathlib import Path
import sys

path, case, text = Path(sys.argv[1]), sys.argv[2], sys.argv[3].encode()
start, end = b"\x1b[?2026h", b"\x1b[?2026l"
raw = (path / "reference.raw").read_bytes().replace(start, b"").replace(end, b"")
assert raw == (path / "candidate.raw").read_bytes(), case
encoded = base64.b64encode(text)
plain = b"\x1b]52;c;" + encoded + b"\x07"
helpers = (path / "candidate.helpers").read_text().splitlines()
chain = ["pbcopy ", "wl-copy ", "xclip -selection clipboard", "xsel --clipboard --input", "clip.exe "]
if case == "helper":
    assert helpers == chain[:3] + [chain[2]]  # The second copy reuses xclip.
    assert (path / "candidate.helpers.bytes").read_bytes() == text * 2
    assert raw == b""
else:
    assert helpers == chain  # Do not retry failed helpers on the second copy.
    if case == "tmux":
        expected = plain + b"\x1bPtmux;" + plain.replace(b"\x1b", b"\x1b\x1b") + b"\x1b\\"
    elif case == "screen":
        encoded = b"\x1b\\\x1bP".join(encoded[i:i + 76] for i in range(0, len(encoded), 76))
        expected = b"\x1bP\x1b]52;c;" + encoded + b"\x07\x1b\\"
    else:
        assert case == "plain"
        expected = plain
    assert raw == expected * 2
print(f"{case}: helper order, payload and {len(raw)} OSC bytes match")
PY
}

check helper xclip
check plain ''
check tmux '' TMUX=fixture
check screen '' STY=fixture TERM=screen-256color
