#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-link.XXXXXX")}
mkdir -p "$out/bin"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Link PTY artifacts: %s\n' "$out"
# Add a single source link to the recorded turn. All screen cells come from the clients.
python3 - "$out/world.json" <<'PYTHON'
import json
from pathlib import Path
import sys

world = json.loads(Path("e2e/worlds/session.json").read_text())
turn_path = "/v1/sessions/0d3140a1-36fd-4e2f-a014-d0264ca9e0aa/transcript"
for exchange in world["exchanges"]:
    if exchange["request"]["path"] == turn_path:
        data = json.loads(exchange["response"]["data"])
        data["turns"][0]["request"] = "[fixture link](https://example.test/vis-tui)"
        exchange["response"]["data"] = json.dumps(data)
Path(sys.argv[1]).write_text(json.dumps(world))
PYTHON

# Record the opener call without launching a browser.
for helper in open xdg-open; do
  cat >"$out/bin/$helper" <<'SH'
#!/bin/sh
printf '%s\n' "$@" >>"$TUIDIFF_OPEN_LOG"
SH
  chmod +x "$out/bin/$helper"
done
export PATH="$out/bin:$PATH" TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-link.tuid"
for theme in dark light; do
  for client in reference candidate; do
    TUIDIFF_OPEN_LOG="$out/$theme-$client.open" \
      e2e/"$client.sh" session "$theme" "$out/$theme-$client" '' \
        --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
  printf 'https://example.test/vis-tui\n' >"$out/expected.open"
  cmp "$out/expected.open" "$out/$theme-reference.open"
  cmp "$out/expected.open" "$out/$theme-candidate.open"
  python3 - "$out/$theme-reference" <<'PYTHON'
import json
from pathlib import Path
import sys

folder = Path(sys.argv[1])
def screen(name):
    frame = json.loads((folder / f"link-{name}.json").read_text())
    return frame["styles"], frame["lines"]

assert screen("rest") == screen("leave"), "Pointer leave did not restore the reference paint"
assert screen("rest") != screen("hover"), "The reference link did not repaint on hover"
PYTHON
done
