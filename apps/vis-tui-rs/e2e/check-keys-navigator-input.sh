#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "target/keys-navigator-input.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}

capture() (
  local client=$1 theme=$2 dir=$3 marker gateway=''
  mkdir -p -- "$dir"
  "$tuidiff" gateway replay e2e/worlds/keys-navigator-input.json --port 0 >"$dir/replay.log" 2>&1 &
  local server=$!
  trap 'kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true' EXIT
  for ((i=0; i<100; i++)); do
    if [[ -s "$dir/replay.log" ]] && read -r marker gateway <"$dir/replay.log" && [[ "$marker" = Gateway: ]]; then break; fi
    gateway=''
    kill -0 "$server" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$gateway" ]] || { cat "$dir/replay.log" >&2; exit 1; }
  TUIDIFF_WORKSPACE=/tmp/tuidiff-keys-nav/project \
    TUIDIFF_SCENARIO=e2e/scenarios/keys-navigator-input.tuid \
    "./e2e/$client.sh" session "$theme" "$dir" "$gateway"
)

for theme in dark light; do
  capture reference "$theme" "$out/$theme-reference"
  capture candidate "$theme" "$out/$theme-candidate"
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
