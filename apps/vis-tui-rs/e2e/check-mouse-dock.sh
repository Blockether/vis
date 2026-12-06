#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-dock.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Dock PTY artifacts: %s\n' "$out"
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

# Add completed rows to the saved team so the dock must scroll.
world = json.loads(Path("e2e/worlds/team-dock.json").read_text())

def grow(rows):
    sample = rows[2]
    for number in range(5, 9):
        rows.append(dict(sample, id=f"a{number}",
                         session_id=f"a0000000-0000-4000-8000-{number:012d}",
                         created_at=sample["created_at"] + number,
                         title=f"Review extra report {number}", task=f"Review extra report {number}"))

for entry in world["exchanges"]:
    response = entry["response"]
    if entry["request"]["path"].endswith("/transcript") and "Read the records" in response.get("data", ""):
        data = json.loads(response["data"])
        if "agents" in data["turns"][0]:
            grow(data["turns"][0]["agents"])
        response["data"] = json.dumps(data)
    for chunk in response.get("chunks", []):
        line = chunk["data"]
        if line.startswith("data: ") and '"agents"' in line and "Read the records" in line:
            data = json.loads(line[6:])
            grow(data["agents"])
            chunk["data"] = "data: " + json.dumps(data) + "\n"
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON
export TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-wheel-dock.tuid"
for theme in dark light; do
  for client in reference candidate; do
    e2e/"$client.sh" team-dock "$theme" "$out/$theme-$client"
    grep -Fq '↑1 above' "$out/$theme-$client/dock-wheel-down.txt"
    cmp "$out/$theme-$client/dock-wheel-rest.txt" "$out/$theme-$client/dock-wheel-up.txt"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
