#!/usr/bin/env bash
# Run size-matrix scenarios in the reference and the Rust client. Compare the cells and
# check the frames that the Rust client sends.
# Usage: e2e/check-sizes.sh OUT [CASE ...]
# SIZES (default "80x24 100x30 120x40 160x50 220x60") and THEMES (default "dark light")
# select the runs. CLIENTS=candidate runs only the Rust client. GOLDEN=DIR compares the
# Rust client with DIR/CASE/SIZE/THEME. RECORD=DIR copies the reference grids to that tree.
set -uo pipefail

cd -- "$(dirname -- "$0")/.."
[[ $# -ge 1 ]] || { printf 'Usage: %s OUT [CASE ...]\n' "$0" >&2; exit 2; }
out=$1
shift
[[ "$out" = /* ]] || out="$PWD/$out"
if [[ $# -eq 0 ]]; then set -- session resize empty ask activity model slash form; fi
sizes=${SIZES:-"80x24 100x30 120x40 160x50 220x60"}
themes=${THEMES:-"dark light"}
clients=${CLIENTS:-"reference candidate"}
golden=${GOLDEN:-}
record=${RECORD:-}
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
status=0

# CASE -> mode world scenario workspace
spec() {
  case "$1" in
    session) echo "session e2e/worlds/session.json e2e/scenarios/parity-session.tuid /tmp/tuidiff-slice/project" ;;
    resize) echo "session e2e/worlds/session.json e2e/scenarios/parity-resize.tuid /tmp/tuidiff-slice/project" ;;
    empty) echo "empty e2e/worlds/empty.json e2e/scenarios/parity-empty.tuid /tmp/tuidiff-slice/project" ;;
    ask) echo "session e2e/worlds/keys-ask.json e2e/scenarios/keys-ask.tuid /tmp/tuidiff-keys-ask/project" ;;
    activity) echo "session e2e/worlds/keys-shared-activity.json e2e/scenarios/keys-shared-activity.tuid /tmp/tuidiff-shared-activity/shared-activity-project" ;;
    model) echo "session e2e/worlds/keys-shared-model.json e2e/scenarios/keys-shared-model.tuid /tmp/tuidiff-shared-sessions/project" ;;
    slash) echo "session e2e/worlds/session.json e2e/scenarios/keys-slash-multiple.tuid /tmp/tuidiff-slice/project" ;;
    form) echo "live-canvas e2e/worlds/error-form.json e2e/scenarios/error-form.tuid /tmp/tuidiff-slice/project" ;;
    *) return 1 ;;
  esac
}

cells() { grep -c ': row \|: cursor ' "$1"; }

for name in "$@"; do
  read -r mode world scenario workspace < <(spec "$name") || { printf 'Unknown case %s\n' "$name" >&2; exit 2; }
  check=steady
  [[ "$name" != resize ]] || check=resize
  for size in $sizes; do
    for theme in $themes; do
      base="$out/$name/$size/$theme"
      for client in $clients; do
        dir="$base/$client"
        rm -rf -- "$dir"
        mkdir -p -- "$dir/gates"
        if ! TUIDIFF_WORKSPACE="${TUIDIFF_WORKSPACE:-$workspace}" TUIDIFF_GATE_DIR="$dir/gates" TUIDIFF_WORLD="$world" TUIDIFF_SCENARIO="$scenario" \
          TUIDIFF_COLS=${size%x*} TUIDIFF_ROWS=${size#*x} TUIDIFF_RAW_OUTPUT=1 \
          "./e2e/$client.sh" "$mode" "$theme" "$dir" >"$dir.log" 2>&1; then
          printf '%s %s %s %s: run failed (%s.log)\n' "$name" "$size" "$theme" "$client" "$dir"
          status=1
        fi
      done
      line="$name $size $theme:"
      if [[ "$clients" == *reference* && "$clients" == *candidate* ]]; then
        "$tuidiff" compare "$base/reference" "$base/candidate" >"$base/compare.txt" 2>&1 || status=1
        line="$line reference $(cells "$base/compare.txt") differences, $(grep 'snapshots equal' "$base/compare.txt");"
      fi
      if [[ -n "$record" && "$clients" == *reference* ]]; then
        mkdir -p -- "$record/$name/$size/$theme"
        cp -- "$base/reference/"*.json "$record/$name/$size/$theme/"
      fi
      if [[ -n "$golden" && "$clients" == *candidate* ]]; then
        "$tuidiff" compare "$golden/$name/$size/$theme" "$base/candidate" >"$base/golden.txt" 2>&1 || status=1
        line="$line golden $(cells "$base/golden.txt") differences, $(grep 'snapshots equal' "$base/golden.txt");"
      fi
      if [[ "$clients" == *candidate* ]]; then
        cols=${size%x*} rows=${size#*x}
        "$tuidiff" frames "$base/candidate/terminal.raw" --cells $((cols * rows)) --check "$check" \
          >"$base/frames.txt" 2>&1 || status=1
        line="$line frames $(tr '\n' ' ' <"$base/frames.txt")"
      fi
      printf '%s\n' "$line"
    done
  done
done
exit "$status"
