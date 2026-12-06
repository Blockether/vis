#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-queue.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Queue PTY artifacts: %s\n' "$out"
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

# Keep the recorded send for row two. Replace the later reorder with a
# send-all receipt and delivery update for row one.
world = json.loads(Path("e2e/worlds/keys-queue-direct.json").read_text())
first = None
for exchange in world["exchanges"]:
    chunks = exchange["response"].get("chunks", [])
    entries = [(i, json.loads(chunk["data"][6:])) for i, chunk in enumerate(chunks)
               if chunk["data"].startswith("data: {")]
    for index, event in entries:
        if event.get("type") == "turn.queued" and event.get("request") == "First queued report":
            first = event
        if event.get("type") == "turn.queued.updated" and event.get("seq") == 6:
            update = event
        if event.get("type") == "turn.queued.moved":
            assert first and event["seq"] == 7
            assert update["deliver"] == "next_iteration"
            update = dict(update, seq=7, turn_id=first["turn_id"],
                          request=first["request"], request_preview=first["request_preview"])
            chunks[index - 1]["data"] = "event: turn.queued.updated\n"
            chunks[index]["data"] = f"data: {json.dumps(update)}\n"
            del chunks[index + 2:]
            break
assert first
sid = first["session_id"]
world["exchanges"].append(dict(
    request=dict(method="POST", path=f"/v1/sessions/{sid}/queue/send-now"),
    response=dict(status=200, headers=[["content-type", "application/json"]], type="http",
                  data=json.dumps(dict(marked=[first["turn_id"]], skipped=[]))),
    trigger=3,
))
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON

capture() (
  local client=$1 theme=$2 dir=$3 marker gateway=''
  mkdir -p -- "$dir"
  export TUIDIFF_GATE_DIR="$dir/gates"
  mkdir -p -- "$TUIDIFF_GATE_DIR"
  "$tuidiff" gateway replay "$out/world.json" --port 0 >"$dir/replay.log" 2>&1 &
  local server=$!
  trap 'kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true' EXIT
  for ((i=0; i<100; i++)); do
    if [[ -s "$dir/replay.log" ]] && read -r marker gateway <"$dir/replay.log" && [[ "$marker" = Gateway: ]]; then break; fi
    gateway=''
    kill -0 "$server" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$gateway" ]] || { cat "$dir/replay.log" >&2; exit 1; }
  TUIDIFF_WORKSPACE=/tmp/tuidiff-keys-direct/queue \
    TUIDIFF_SCENARIO=e2e/scenarios/keys-mouse-queue.tuid \
    "./e2e/$client.sh" session "$theme" "$dir" "$gateway"
)

for theme in dark light; do
  capture reference "$theme" "$out/$theme-reference"
  capture candidate "$theme" "$out/$theme-candidate"
  for client in reference candidate; do
    grep -Fq 'Space mark' "$out/$theme-$client/queue-edit-pointer.txt"
    grep -Fq 'Unsend (C-x q 2)' "$out/$theme-$client/queue-send-pointer.txt"
    grep -Fq 'Unsend (C-x q 1)' "$out/$theme-$client/queue-all-pointer.txt"
    ! grep -Eq 'not recorded: (PATCH .*turns/|POST .*queue/send-now)' "$out/$theme-$client/replay.log"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
