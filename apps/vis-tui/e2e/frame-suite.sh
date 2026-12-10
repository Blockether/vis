#!/usr/bin/env bash
set -euo pipefail
[[ $# == 2 ]] || { printf 'Usage: %s dark|light OUT\n' "$0" >&2; exit 2; }
app=$(cd -- "$(dirname -- "$0")/.." && pwd -P)
private=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-frame.XXXXXX")
trap 'rm -r -- "$private"' EXIT
node "$app/e2e/frame-world.mjs" >"$private/world.json"
TUIDIFF_SCENARIO=e2e/scenarios/frame-suite.tuid TUIDIFF_WORLD="$private/world.json" TUIDIFF_GATE_DIR="$private" TUIDIFF_RAW_OUTPUT=1 \
  "$app/e2e/candidate.sh" session "$1" "$2"
"${TUIDIFF_BIN:-${CARGO_TARGET_DIR:-$app/../../target}/debug/tuidiff}" frames "$2/terminal.raw" --check resize
