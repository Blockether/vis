#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-large-paste.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Paste PTY artifacts: %s\n' "$out"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-large-paste.tuid"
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
  "$tuidiff" gateway replay e2e/worlds/session.json --port 0 >"$out/$client.replay" 2>&1 &
  world=$!
  "$tuidiff" gateway record --upstream "$(address "$out/$client.replay")" \
    --token fixture --out "$out/$client.json" --port 0 >"$out/$client.record" 2>&1 &
  relay=$!
  e2e/"$client.sh" session dark "$out/$client" "$(address "$out/$client.record")"
  stop "$relay" "$world"
  relay= world=
done
"$tuidiff" compare "$out/reference" "$out/candidate"
python3 - "$out" <<'PYTHON'
import json
from pathlib import Path
import sys

root = Path(sys.argv[1])
for client in ("reference", "candidate"):
    world = json.loads((root / f"{client}.json").read_text())
    bodies = [json.loads(row["request"]["body"]) for row in world["exchanges"]
              if row["request"]["method"] == "POST" and row["request"]["path"].endswith("/turns")]
    assert bodies, (client, "no submit request")
    expected = (
        "Alpha\n[Pasted #2: 1 line, 90B] $\\path and "
        "Monday Tuesday Wednesday Thursday Friday Saturday Sunday Monday Tuesday Wednesday Thursday"
    )
    first, rest = expected.split(" and ", 1)
    display = (f"\n````vis-paste\n[Pasted #1: 2 lines, 37B]\n{first}\n````\n and "
               f"\n````vis-paste\n[Pasted #2: 1 line, 90B]\n{rest}\n````\n")
    for body in bodies:
        assert body["request"] == expected, (client, body["request"])
        assert body["display_request"] == display, (client, body)
    print(f"{client}: {len(bodies)} attempts with exact expanded and display text")
PYTHON
