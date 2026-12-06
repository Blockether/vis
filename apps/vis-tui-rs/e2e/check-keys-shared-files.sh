#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "target/keys-shared-files.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
export TUIDIFF_SCENARIO=e2e/scenarios/keys-shared-files.tuid
export TUIDIFF_WORKSPACE=${TUIDIFF_WORKSPACE:-/tmp/tuidiff-shared-chords/project}
mkdir -p -- "$TUIDIFF_WORKSPACE"
picture="$TUIDIFF_WORKSPACE/picture.png"
if [[ ! -e "$picture" && ! -L "$picture" ]]; then
  (set -o noclobber; cat e2e/fixtures/keys-shared-picture.png >"$picture")
fi
cmp e2e/fixtures/keys-shared-picture.png "$picture"

capture() (
  local client=$1 theme=$2 dir=$3 marker gateway=''
  mkdir -p -- "$dir"
  "$tuidiff" gateway replay e2e/worlds/keys-shared-files.json --port 0 >"$dir/replay.log" 2>&1 &
  local server=$!
  trap 'kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true' EXIT
  for ((i=0; i<100; i++)); do
    if [[ -s "$dir/replay.log" ]] && read -r marker gateway <"$dir/replay.log" && [[ "$marker" = Gateway: ]]; then break; fi
    gateway=''
    kill -0 "$server" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$gateway" ]] || { cat "$dir/replay.log" >&2; exit 1; }
  "./e2e/$client.sh" session "$theme" "$dir" "$gateway"
)

if [[ $# -eq 0 ]]; then set -- dark light; fi
for theme in "$@"; do
  capture reference "$theme" "$out/$theme-reference"
  capture candidate "$theme" "$out/$theme-candidate"
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
