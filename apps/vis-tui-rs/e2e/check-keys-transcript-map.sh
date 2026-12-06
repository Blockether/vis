#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "target/keys-transcript-map.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-transcript-map.tuid"
for theme in dark light; do
  for client in reference candidate; do
    "./e2e/$client.sh" live-canvas "$theme" "$out/$theme-$client"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
