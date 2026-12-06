#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
if [[ $# -eq 0 ]]; then set -- groups fork; fi
mkdir -p target
out=$(mktemp -d "target/keys-shared.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
for scene in "$@"; do
  case "$scene" in
    groups) world=e2e/worlds/palette-groups.json ;;
    fork) world=e2e/worlds/palette-saved-fork.json ;;
    *) printf 'Unknown shared chord scene: %s\n' "$scene" >&2; exit 2 ;;
  esac
  export TUIDIFF_WORLD="$world"
  export TUIDIFF_SCENARIO="e2e/scenarios/keys-shared-$scene.tuid"
  for theme in dark light; do
    ./e2e/reference.sh session "$theme" "$out/$scene-$theme-reference"
    ./e2e/candidate.sh session "$theme" "$out/$scene-$theme-candidate"
    "$tuidiff" compare "$out/$scene-$theme-reference" "$out/$scene-$theme-candidate"
  done
done
