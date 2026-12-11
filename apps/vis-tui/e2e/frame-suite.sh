#!/usr/bin/env bash
set -euo pipefail

usage() {
  printf 'Usage: %s dark|light OUT\n       %s compare dark|light OUT LEFT_BIN RIGHT_BIN\n' "$0" "$0" >&2
  exit 2
}

app=$(cd -- "$(dirname -- "$0")/.." && pwd -P)
tuidiff=${TUIDIFF_BIN:-${CARGO_TARGET_DIR:-$app/../../target}/debug/tuidiff}
cols=${TUIDIFF_COLS:-120}
rows=${TUIDIFF_ROWS:-40}
quiet=${TUIDIFF_FRAME_IDLE_MS:-150}
[[ $cols =~ ^[1-9][0-9]{0,2}$ && $rows =~ ^[1-9][0-9]{0,2}$ && $quiet =~ ^[1-9][0-9]{0,3}$ ]] || usage
(( cols >= 80 && rows >= 40 && quiet >= 150 )) || usage

private=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-frame.XXXXXX")
trap 'rm -r -- "$private"' EXIT
node "$app/e2e/frame-world.mjs" >"$private/world.json"
# Keep the same width changes at every start size, and never shorten a quiet wait.
awk -v cols="$cols" -v rows="$rows" -v quiet="$quiet" '
  $1 == "resize" { $2 += cols - 120; $3 += rows - 40 }
  $1 == "wait-idle" && $2 < quiet { $2 = quiet }
  { print }
' "$app/e2e/scenarios/frame-suite.tuid" >"$private/scenario.tuid"

capture() {
  local theme=$1 out=$2
  [[ ! -e "$out" ]] || { printf 'Output already exists: %s\n' "$out" >&2; return 1; }
  mkdir -p -- "$out" || return
  local gates
  gates=$(mktemp -d "$private/gates.XXXXXX") || return
  # Keep both the checkout and host Git status out of the replay footer.
  local scenario_status=0
  TUIDIFF_ROOT="$private/project" GIT_CEILING_DIRECTORIES="$private" \
    TUIDIFF_SCENARIO="$private/scenario.tuid" TUIDIFF_WORLD="$private/world.json" \
    TUIDIFF_GATE_DIR="$gates" TUIDIFF_RAW_OUTPUT=1 "$app/e2e/candidate.sh" session "$theme" "$out" || scenario_status=$?
  "$tuidiff" frames "$out/terminal.raw" --check resize || return
  return "$scenario_status"
}

case "${1:-}" in
  compare)
    [[ $# == 5 && "$4" = /* && "$5" = /* ]] || usage
    # Guard both runs even when one fails; keep their artifacts for diagnosis.
    left=0 right=0
    VIS_TUI_BIN="$4" capture "$2" "$3/left" || left=$?
    VIS_TUI_BIN="$5" capture "$2" "$3/right" || right=$?
    (( left == 0 && right == 0 )) || exit 1
    node "$app/e2e/frame-compare.mjs" "$3/left" "$3/right"
    ;;
  *)
    [[ $# == 2 ]] || usage
    capture "$1" "$2"
    ;;
esac
