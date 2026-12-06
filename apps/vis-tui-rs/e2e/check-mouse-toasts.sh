#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-toasts.XXXXXX")}
mkdir -p "$out/bin"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Toast PTY artifacts: %s\n' "$out"
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

# Replace the view events in the saved session with two session notices.
world = json.loads(Path("e2e/worlds/live-canvas.json").read_text())
for exchange in world["exchanges"]:
    request = exchange["request"]
    sids = dict(request.get("query", [])).get("sids")
    if request["path"] != "/v1/events" or sids is None:
        continue
    session = sids.split(":")[0]
    chunks = exchange["response"]["chunks"]
    assert chunks[3]["data"] == "\n"
    del chunks[4:]
    texts = ("The first notice is ready.", "Read https://example.invalid/report")
    for seq, text in enumerate(texts, 1):
        event = dict(schema=1, seq=seq, ts=1796523263000, session_id=session,
                     type="notification", scope="session", level="info",
                     notice_id=f"mouse-toast-{seq}", text=text)
        lines = (f"id: {seq}\n", "event: notification\n", f"data: {json.dumps(event)}\n", "\n")
        chunks.extend(dict(at_ms=2000 + 300 * seq + i, data=line)
                      for i, line in enumerate(lines))
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON

# Do not open a real browser. Check the URL the click sends to the opener.
cat >"$out/bin/open" <<'OPEN'
#!/bin/sh
set -eu
[ "$#" -eq 1 ]
printf '%s\n' "$1" >>"$VIS_TEST_OPENED"
OPEN
chmod +x "$out/bin/open"
for cmd in xdg-open wslview gio kde-open5 gnome-open explorer.exe; do
  ln -sf open "$out/bin/$cmd"
done
export PATH="$out/bin:$PATH"
export TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-toasts.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    export VIS_TEST_OPENED="$out/$theme-$client.opened"
    : >"$VIS_TEST_OPENED"
    e2e/"$client.sh" live-canvas "$theme" "$frames"
    [[ $(cat "$VIS_TEST_OPENED") == 'https://example.invalid/report' ]]
    grep -Fq ' 1/2 │' "$frames/toast-two.txt"
    grep -Fq ' 2/2 │' "$frames/toast-next.txt"
    [[ $(cat "$frames/toast-dismiss-first.txt") != *' 1/2 │'* ]]
    [[ $(cat "$frames/toast-dismiss-last.txt") != *'example.invalid/report'* ]]
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
