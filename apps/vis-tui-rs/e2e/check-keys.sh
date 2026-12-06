#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
if [[ $# -eq 0 ]]; then set -- navigation slash; fi
mkdir -p target
out=$(mktemp -d "target/keys.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-target/debug/tuidiff}
for name in "$@"; do
  world=${TUIDIFF_WORLD:-e2e/worlds/session.json}
  save_artifacts=0
  case "$name" in
    navigation|slash|sidebar|palette-conversation|palette-session|palette-fork-transfer|palette-aliases) ;;
    palette-saved-fork|palette-close-tab) world=${TUIDIFF_WORLD:-e2e/worlds/palette-saved-fork.json} ;;
    palette-groups) world=${TUIDIFF_WORLD:-e2e/worlds/palette-groups.json} ;;
    palette-lifecycle) world=${TUIDIFF_WORLD:-e2e/worlds/palette-lifecycle.json} ;;
    palette-delete-last) world=${TUIDIFF_WORLD:-e2e/worlds/palette-delete-last.json} ;;
    palette-rename) world=${TUIDIFF_WORLD:-e2e/worlds/palette-rename.json} ;;
    palette-metrics) world=${TUIDIFF_WORLD:-e2e/worlds/keys-shared-metrics.json} ;;
    palette-fork-turn-saved) world=${TUIDIFF_WORLD:-e2e/worlds/keys-shared-transfer.json} ;;
    palette-new-session|palette-new-session-typed) world=${TUIDIFF_WORLD:-e2e/worlds/palette-new-session.json} ;;
    palette-import)
      world=${TUIDIFF_WORLD:-e2e/worlds/palette-import.json}
      save_artifacts=1 ;;
    palette-saved-transfer)
      world=${TUIDIFF_WORLD:-e2e/worlds/palette-saved-transfer.json}
      save_artifacts=1 ;;
    palette-fold-labels) ;;
    palette-team|palette-tools) world=${TUIDIFF_WORLD:-e2e/worlds/palette-tools.json} ;;
    palette-settings) world=${TUIDIFF_WORLD:-e2e/worlds/palette-settings.json} ;;
    palette-group-settings) world=${TUIDIFF_WORLD:-e2e/worlds/palette-group-settings.json} ;;
    extensions) world=${TUIDIFF_WORLD:-e2e/worlds/extensions.json} ;;
    *) exit 2 ;;
  esac
  export TUIDIFF_SCENARIO="e2e/scenarios/keys-$name.tuid"
  for theme in dark light; do
    ref="$out/$name-$theme-reference"
    rust="$out/$name-$theme-rust"
    if [[ "$name" = palette-close-tab ]]; then
      # The reference lists this action but does not close the tab.
      TUIDIFF_WORLD="$world" ./e2e/candidate.sh session "$theme" "$rust"
      continue
    fi
    mkdir -p -- "$ref/gates" "$rust/gates"
    TUIDIFF_GATE_DIR="$ref/gates" TUIDIFF_SAVE_ARTIFACTS="$save_artifacts" TUIDIFF_WORLD="$world" ./e2e/reference.sh session "$theme" "$ref"
    TUIDIFF_GATE_DIR="$rust/gates" TUIDIFF_SAVE_ARTIFACTS="$save_artifacts" TUIDIFF_WORLD="$world" ./e2e/candidate.sh session "$theme" "$rust"
    "$tuidiff" compare "$ref" "$rust"
    if [[ "$save_artifacts" = 1 ]]; then
      file="home/Downloads/Vis Artifacts/audit-the-sample-0d3140a1.json"
      cmp -- "$ref/$file" "$rust/$file"
    fi
  done
done
