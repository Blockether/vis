#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
export TUIDIFF_WORKSPACE=/tmp/tuidiff-keys-board/project TUIDIFF_WORLD="$PWD/e2e/worlds/keys-viewer-board.json" TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-viewer-board.tuid"
out=$(mktemp -d target/keys-viewer-board.XXXXXX)
printf 'Captures: %s\n' "$out"
for theme in dark light; do
  for client in reference candidate; do
    "./e2e/$client.sh" live-motion "$theme" "$out/$theme-$client"
  done
  "${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}" compare "$out/$theme-reference" "$out/$theme-candidate"
done
