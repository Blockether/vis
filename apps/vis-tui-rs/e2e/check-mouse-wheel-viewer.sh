#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-viewer.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Viewer PTY artifacts: %s\n' "$out"
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

# Add rows to the recorded viewer so it must scroll.
world = json.loads(Path("e2e/worlds/error-live-view.json").read_text())
for exchange in world["exchanges"]:
    for chunk in exchange["response"].get("chunks", []):
        data = chunk["data"]
        if data.startswith("data: ") and '"type":"view.open"' in data:
            event = json.loads(data[6:])
            assert event["view"]["placement"] == "inline"
            event["view"]["nodes"].extend(
                dict(type="paragraph", id=f"row-{n}", text=f"Tall report row {n:02d}")
                for n in range(1, 51)
            )
            chunk["data"] = f"data: {json.dumps(event)}\n"
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON
export TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-wheel-viewer.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    e2e/"$client.sh" live-canvas "$theme" "$frames"
    grep -Fq 'Tall report row 40' "$frames/overflow-up.txt"
    [[ $(cat "$frames/overflow-rest.txt") != *'Tall report row 40'* ]]
    cmp "$frames/overflow-rest.txt" "$frames/overflow-return.txt"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
