#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-background-stop.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Background stop PTY artifacts: %s\n' "$out"
export TUIDIFF_SCENARIO=${TUIDIFF_SCENARIO:-$PWD/e2e/scenarios/keys-mouse-background-stop.tuid}
sid=a43e2fd6-ecf0-4202-8aca-dbfc0e447496
python3 - "$out" "$sid" <<'PYTHON'
import json
from pathlib import Path
import sys

# Accept the cancel writes for the two running tasks in the recorded team world.
root, sid = Path(sys.argv[1]), sys.argv[2]
world = json.loads(Path("e2e/worlds/team-dock.json").read_text())
fixture = Path("../../packages/vis-contract/resources/vis-contract/fixtures/gateway-answers.json")
answers = json.loads(fixture.read_text())
response = answers["answers"]["POST /v1/sessions/:sid/tasks/:task-id/cancel"]
assert response == {"requested": True}, response
for task in ("t1", "t2"):
    world["exchanges"].append({
        "request": {"method": "POST", "path": f"/v1/sessions/{sid}/tasks/{task}/cancel"},
        "response": {"status": 200, "type": "http", "data": json.dumps(response),
                     "headers": [["content-type", "application/json"]]},
    })
(root / "world.json").write_text(json.dumps(world))
PYTHON

stop() {
  kill "$@" 2>/dev/null || true
  for pid in "$@"; do wait "$pid" 2>/dev/null || true; done
}
cleanup() {
  if [[ -n ${relay:-} ]]; then stop "$relay"; fi
  if [[ -n ${world:-} ]]; then stop "$world"; fi
}
trap cleanup EXIT
address() {
  for ((i=0; i<100; i++)); do
    if [[ -s $1 ]] && read -r marker url <"$1" && [[ $marker = Gateway: ]]; then
      printf '%s\n' "$url"
      return
    fi
    sleep .05
  done
  cat "$1" >&2
  return 1
}
for client in reference candidate; do
  "$tuidiff" gateway replay "$out/world.json" --port 0 --timing >"$out/$client.replay" 2>&1 &
  world=$!
  "$tuidiff" gateway record --upstream "$(address "$out/$client.replay")" \
    --token fixture --out "$out/$client.json" --port 0 >"$out/$client.record" 2>&1 &
  relay=$!
  e2e/"$client.sh" session dark "$out/$client" "$(address "$out/$client.record")" --session-id "$sid"
  stop "$relay" "$world"
  relay= world=
done
"$tuidiff" compare "$out/reference" "$out/candidate"
python3 - "$out" "$sid" <<'PYTHON'
import json
from pathlib import Path
import sys

root, sid = Path(sys.argv[1]), sys.argv[2]
expected = [f"/v1/sessions/{sid}/tasks/{task}/cancel" for task in ("t2", "t1")]
for client in ("reference", "candidate"):
    world = json.loads((root / f"{client}.json").read_text())
    writes = [row for row in world["exchanges"] if row["request"]["method"] == "POST"
              and row["request"]["path"].endswith("/cancel")]
    assert [row["request"]["path"] for row in writes] == expected, writes
    assert all(row["response"]["status"] == 200 for row in writes), writes
    for step, count in (("one", 1), ("all", 2)):
        frame = (root / client / f"background-stop-{step}.txt").read_text()
        assert frame.count("stopping…") == count, (client, step)
    print(f"{client}: selected task, then remaining task; no repeated POST")
PYTHON
