#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-sidebar.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Mouse PTY artifacts: %s\n' "$out"
for theme in dark light; do
  for scene in sidebar sidebar-paste; do
    for client in reference candidate; do
      TUIDIFF_WORLD="$PWD/e2e/worlds/keys-sidebar-rows.json" \
        TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-$scene.tuid" \
        "e2e/$client.sh" session "$theme" "$out/$theme-$scene-$client"
    done
    "$tuidiff" compare "$out/$theme-$scene-reference" "$out/$theme-$scene-candidate"
  done
done
