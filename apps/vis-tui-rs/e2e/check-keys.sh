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
  case "$name" in
    navigation|slash|sidebar|palette-conversation|palette-session|palette-fork-transfer|palette-aliases) ;;
    palette-saved-fork|palette-close-tab) world=${TUIDIFF_WORLD:-e2e/worlds/palette-saved-fork.json} ;;
    palette-groups) world=${TUIDIFF_WORLD:-e2e/worlds/palette-groups.json} ;;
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
    TUIDIFF_WORLD="$world" ./e2e/reference.sh session "$theme" "$ref"
    TUIDIFF_WORLD="$world" ./e2e/candidate.sh session "$theme" "$rust"
    "$tuidiff" compare "$ref" "$rust"
  done
done
