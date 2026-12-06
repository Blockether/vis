#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-table.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Table PTY artifacts: %s\n' "$out"
# Add the same attachment fence to both clients' recorded turn.
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

world = json.loads(Path("e2e/worlds/session.json").read_text())
turn_path = "/v1/sessions/0d3140a1-36fd-4e2f-a014-d0264ca9e0aa/transcript"
csv = "name,qty,note\n" + "".join(f"row{i},{i},note{i}\n" for i in range(12))
size = len(csv.encode())
for exchange in world["exchanges"]:
    if exchange["request"]["path"] == turn_path:
        data = json.loads(exchange["response"]["data"])
        content = data["turns"][0]["content"][0]
        content["markdown"] += (
            f"\n\n````vis-table\n[Table: fleet.csv 12 rows × 3 cols, {size} B]"
            f"\nfleet.csv\ntext/csv\n3x12\n{size} B\n{csv}````\n"
        )
        exchange["response"]["data"] = json.dumps(data)
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON

export TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-table.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    e2e/"$client.sh" session "$theme" "$frames" '' --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa
    grep -Fq '2 more rows' "$frames/table-inline.txt"
    cmp "$frames/table-inline.txt" "$frames/table-click.txt"
    grep -Fq 'fleet.csv  12 rows x 3 cols' "$frames/table-open.txt"
    grep -Fq 'row11' "$frames/table-open.txt"
    grep -Fq '▸name ↑' "$frames/table-sorted.txt"
    cmp "$frames/table-inline.txt" "$frames/table-closed.txt"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
