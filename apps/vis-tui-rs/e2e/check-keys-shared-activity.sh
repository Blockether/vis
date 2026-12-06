#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "$PWD/target/shared-activity.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
export TUIDIFF_WORKSPACE=/tmp/tuidiff-shared-activity/shared-activity-project
mkdir -p "$TUIDIFF_WORKSPACE"
export TUIDIFF_WORLD=e2e/worlds/keys-shared-activity.json
export TUIDIFF_SCENARIO=e2e/scenarios/keys-shared-activity.tuid
for theme in dark light; do
  for client in reference candidate; do
    export TUIDIFF_GATE_DIR="$out/gates-$client-$theme"
    mkdir -p "$TUIDIFF_GATE_DIR"
    "./e2e/$client.sh" session "$theme" "$out/$client-$theme"
  done
  "$tuidiff" compare "$out/reference-$theme" "$out/candidate-$theme"
done
