#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "target/keys-viewer-controls.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-viewer-controls.tuid"
for theme in dark light; do
  for client in reference candidate; do
    TUIDIFF_WORLD="$PWD/e2e/worlds/error-live-view.json" "./e2e/$client.sh" live-motion "$theme" "$out/$theme-$client"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
