#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-map.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'App map PTY artifacts: %s\n' "$out"
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

# Add cards to the recorded app so the camera can pan.
world = json.loads(Path("e2e/worlds/keys-session-apps.json").read_text())
for exchange in world["exchanges"]:
    data = exchange["response"].get("data", "")
    if '"cards"' not in data:
        continue
    payload = json.loads(data)
    board = payload["view"]["nodes"][0]
    board["flow"] = "right"
    cards = board["cards"]
    for number in range(1, 10):
        cards.append(dict(id=f"report-{number}", title=f"Report {number:02d}",
                          edges=[dict(label="next", **{"from": cards[-1]["id"]})]))
    exchange["response"]["data"] = json.dumps(payload, separators=(",", ":"))
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON
export TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_WORKSPACE=/tmp/tuidiff-keys-apps/project
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-map-gesture.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    e2e/"$client.sh" session "$theme" "$frames"
    grep -Fq 'Overview · Plan · 0,0' "$frames/map-rest.txt"
    grep -Fq 'Far · Plan · End: reset · 49,0' "$frames/map-zoom.txt"
    grep -Fq 'Far · Plan · End: reset · 62,0' "$frames/map-shift-wheel.txt"
    grep -Fq 'Far · Plan · End: reset · 92,0' "$frames/map-drag.txt"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
