#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-chrome.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Mouse PTY artifacts: %s\n' "$out"
for theme in dark light; do
  for scene in chrome breadcrumb fork; do
    cols=120 mode=session world="$PWD/e2e/worlds/session.json"
    case "$scene" in
      chrome) cols=140 ;;
      breadcrumb) mode=team-dock; world="$PWD/e2e/worlds/team-dock.json" ;;
      fork) world="$PWD/e2e/worlds/keys-shared-transfer.json" ;;
    esac
    for client in reference candidate; do
      TUIDIFF_COLS="$cols" TUIDIFF_WORLD="$world" \
        TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-$scene.tuid" \
        "e2e/$client.sh" "$mode" "$theme" "$out/$theme-$scene-$client"
      if [[ "$scene" = chrome ]]; then
        cmp "$out/$theme-$scene-$client/chrome-initial.txt" \
          "$out/$theme-$scene-$client/chrome-limits.txt"
      fi
    done
    "$tuidiff" compare "$out/$theme-$scene-reference" "$out/$theme-$scene-candidate"
  done
done
