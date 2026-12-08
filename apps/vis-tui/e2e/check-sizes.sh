#!/usr/bin/env bash
# Run replay scenarios at each terminal size. Check the expected text and frame updates.
# Usage: e2e/check-sizes.sh OUT [CASE ...]
# Set SIZES and THEMES to select the runs.
set -uo pipefail

cd -- "$(dirname -- "$0")/.."
[[ $# -ge 1 ]] || { printf 'Usage: %s OUT [CASE ...]\n' "$0" >&2; exit 2; }
out=$1
shift
[[ "$out" = /* ]] || out="$PWD/$out"
if [[ $# -eq 0 ]]; then set -- session resize empty ask activity model slash form; fi
sizes=${SIZES:-"80x24 100x30 120x40 160x50 220x60"}
themes=${THEMES:-"dark light"}
tuidiff=${TUIDIFF_BIN:-${CARGO_TARGET_DIR:-$PWD/../../target}/debug/tuidiff}
status=0

# CASE -> mode world scenario workspace
spec() {
  case "$1" in
    session) echo "session e2e/worlds/session.json e2e/scenarios/sizes-session.tuid /tmp/tuidiff-slice/project" ;;
    resize) echo "session e2e/worlds/session.json e2e/scenarios/sizes-resize.tuid /tmp/tuidiff-slice/project" ;;
    empty) echo "empty e2e/worlds/empty.json e2e/scenarios/sizes-empty.tuid /tmp/tuidiff-slice/project" ;;
    ask) echo "session e2e/worlds/keys-ask.json e2e/scenarios/keys-ask.tuid /tmp/tuidiff-keys-ask/project" ;;
    activity) echo "session e2e/worlds/keys-shared-activity.json e2e/scenarios/keys-shared-activity.tuid /tmp/tuidiff-shared-activity/shared-activity-project" ;;
    model) echo "session e2e/worlds/keys-shared-model.json e2e/scenarios/keys-shared-model.tuid /tmp/tuidiff-shared-sessions/project" ;;
    slash) echo "session e2e/worlds/session.json e2e/scenarios/keys-slash-multiple.tuid /tmp/tuidiff-slice/project" ;;
    form) echo "live-canvas e2e/worlds/error-form.json e2e/scenarios/error-form.tuid /tmp/tuidiff-slice/project" ;;
    *) return 1 ;;
  esac
}

for name in "$@"; do
  read -r mode world scenario workspace < <(spec "$name") || { printf 'Unknown case %s\n' "$name" >&2; exit 2; }
  check=steady
  [[ "$name" != resize ]] || check=resize
  for size in $sizes; do
    for theme in $themes; do
      base="$out/$name/$size/$theme"
      dir="$base/candidate"
      mkdir -p -- "$dir" || exit 1
      rm -f -- "$dir/terminal.raw" || exit 1
      if ! TUIDIFF_WORKSPACE="${TUIDIFF_WORKSPACE:-$workspace}" TUIDIFF_GATE_DIR= TUIDIFF_WORLD="$world" TUIDIFF_SCENARIO="$scenario" \
        TUIDIFF_COLS=${size%x*} TUIDIFF_ROWS=${size#*x} TUIDIFF_RAW_OUTPUT=1 \
        ./e2e/candidate.sh "$mode" "$theme" "$dir" >"$dir.log" 2>&1; then
        printf '%s %s %s: run failed (%s.log)\n' "$name" "$size" "$theme" "$dir"
        cat "$dir.log" >&2
        status=1
        continue
      fi
      cols=${size%x*} rows=${size#*x}
      "$tuidiff" frames "$dir/terminal.raw" --cells $((cols * rows)) --check "$check" \
        >"$base/frames.txt" 2>&1 || status=1
      printf '%s %s %s: %s\n' "$name" "$size" "$theme" "$(tr '\n' ' ' <"$base/frames.txt")"
    done
  done
done
exit "$status"
