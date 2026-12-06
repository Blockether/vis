#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-browser.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Browser PTY artifacts: %s\n' "$out"
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

# Add dated copies of the saved empty session so the list must scroll.
world = json.loads(Path("e2e/worlds/session.json").read_text())
empty = "c55b6250-1526-4b99-88a5-45eb99d89f51"
base = f"/v1/sessions/{empty}/"
preview = [entry for entry in world["exchanges"] if entry["request"]["path"].startswith(base)
           and entry["request"]["path"].endswith(("/transcript", "/forks"))]
assert len(preview) == 2
# Match the read marker when the empty session opens at startup.
dock = json.loads(Path("e2e/worlds/team-dock.json").read_text())
read = next(entry for entry in dock["exchanges"] if entry["request"]["path"].endswith("/read"))
marker = dict(json.loads(read["response"]["data"]), session_id=empty, seen_answers=0)
world["exchanges"].append(dict(read, request=dict(read["request"], path=base + "read"),
    response=dict(read["response"], data=json.dumps(marker))))
added = set()
for exchange in list(world["exchanges"]):
    request = exchange["request"]
    if request["path"] != "/v1/sessions/actions/search" or ["q", ""] not in request.get("query", []):
        continue
    response = exchange["response"]
    result = json.loads(response["data"])
    sample = next(row for row in result["sessions"] if row["id"] == empty)
    last = result["sessions"][-1]
    for number in range(1, 39):
        sid = f"b0000000-0000-4000-8000-{number:012d}"
        stamp = last.get("modified_at", last["created_at"]) - number * 60000
        result["sessions"].append(dict(sample, id=sid, title=f"Saved report {number:02d}",
            modified_at=stamp, created_at=stamp,
            agent=dict(sample["agent"], session_id=sid, leader_id=sid)))
        if sid not in added:
            for entry in preview:
                request = entry["request"]
                world["exchanges"].append(dict(entry, request=dict(request, path=request["path"].replace(empty, sid))))
            added.add(sid)
    result["total"] = len(result["sessions"])
    response["data"] = json.dumps(result)
assert len(added) == 38
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON
export TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-browser-track.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    e2e/"$client.sh" session "$theme" "$frames"
    cmp "$frames/browser-track-rest.txt" "$frames/browser-track-press.txt"
    cmp "$frames/browser-track-drag.txt" "$frames/browser-track-release.txt"
    cmp "$frames/browser-track-release.txt" "$frames/browser-track-unarmed.txt"
    cmp "$frames/browser-track-jump.txt" "$frames/browser-track-jump-release.txt"
    grep -Fq 'Saved report 05' "$frames/browser-track-drag.txt"
    grep -Fq 'Saved report 38' "$frames/browser-track-jump.txt"
    if grep -Fq 'not recorded:' "$frames/replay-session.log"; then
      cat "$frames/replay-session.log" >&2
      exit 1
    fi
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
