#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "$PWD/target/shared-images.XXXXXX")
printf 'Captures: %s\n' "$out"
scene=${1:-local}
case "$scene" in
  local) project=project; world=turn-stream; scenario=keys-shared-images; count=1 ;;
  saved|saved-mouse)
    project=shared-history-project
    world=keys-shared-saved-image
    if [[ "$scene" == saved ]]; then
      scenario=keys-shared-saved-image; count=2
    else
      scenario=keys-mouse-saved-image; count=1
    fi ;;
  *) printf 'Expected local, saved or saved-mouse\n' >&2; exit 2 ;;
esac
mkdir -p "$out/bin" "$out/$project"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}

# Keep the fixture image in the private workspace. The world still contains
# the original recorded requests and responses with only the workspace moved.
python3 - "$out" "$project" "$world" <<'PYTHON'
import base64
import json
from pathlib import Path
import sys

out = Path(sys.argv[1])
workspace = out / sys.argv[2]
fixture = Path("../../packages/vis-contract/resources/vis-contract/fixtures/app-pictures.json")
picture = next(row["picture"] for row in json.loads(fixture.read_text())["accepted"] if row["name"] == "png")
(out / "expected.png").write_bytes(base64.b64decode(picture["data"]))
if sys.argv[3] == "turn-stream":
    (workspace / "sample.png").write_bytes((out / "expected.png").read_bytes())
def move_workspace(value):
    if isinstance(value, dict):
        return {key: move_workspace(child) for key, child in value.items()}
    if isinstance(value, list):
        return [move_workspace(child) for child in value]
    if isinstance(value, str):
        for slash in ("\\/", "/"):
            for old in (
                "/private/tmp/tuidiff-turn/project", "/tmp/tuidiff-turn/project",
                "/tmp/tuidiff-shared-history/shared-history-project",
            ):
                value = value.replace(old.replace("/", slash), str(workspace).replace("/", slash))
    return value

world = json.loads(Path(f"e2e/worlds/{sys.argv[3]}.json").read_text())
(out / "world.json").write_text(json.dumps(move_workspace(world)))
PYTHON

# Intercept the opener to check the path and the bytes it receives.
cat >"$out/bin/open" <<'OPEN'
#!/bin/sh
set -eu
[ "$#" -eq 1 ]
if [ "$VIS_TEST_SCENE" = local ]; then
  [ "$1" = "$VIS_TEST_PICTURE" ]
fi
cmp "$VIS_TEST_EXPECTED" "$1"
printf '%s\n' "$1" >>"$VIS_TEST_OPENED"
OPEN
chmod +x "$out/bin/open"
for cmd in xdg-open wslview gio kde-open5 gnome-open explorer.exe; do
  ln -s open "$out/bin/$cmd"
done
export PATH="$out/bin:$PATH"
export VIS_TEST_PICTURE="$out/$project/sample.png"
export VIS_TEST_SCENE="$scene" VIS_TEST_EXPECTED="$out/expected.png"
export TUIDIFF_WORKSPACE="$out/$project"
export TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="e2e/scenarios/$scenario.tuid"
for theme in dark light; do
  for client in reference candidate; do
    export TUIDIFF_GATE_DIR="$out/gates-$client-$theme"
    mkdir -p "$TUIDIFF_GATE_DIR"
    export VIS_TEST_OPENED="$out/$client-$theme.opened"
    "./e2e/$client.sh" session "$theme" "$out/$client-$theme"
    test "$(wc -l <"$VIS_TEST_OPENED")" -eq "$count"
  done
  "$tuidiff" compare "$out/reference-$theme" "$out/candidate-$theme"
done
