#!/usr/bin/env bash
set -euo pipefail

[[ $# == 1 ]] || { printf 'Usage: %s NEW_OUT\n' "$0" >&2; exit 2; }
out=$1
[[ "$out" = /* ]] || out="$PWD/$out"
mkdir -- "$out"
app=$(cd -- "$(dirname -- "$0")/.." && pwd -P)
tuidiff=${TUIDIFF_BIN:-"$app/target/debug/tuidiff"}
for size in 120-40 80-24; do
  export TUIDIFF_COLS=${size%-*} TUIDIFF_ROWS=${size#*-}
  for theme in dark light; do
    for scene in turn-stream turn-stop turn-ctrl-c; do
      dir="$out/$size/$theme/$scene"
      printf '%s %s %s\n' "$size" "$theme" "$scene"
      for client in reference candidate; do
        "$app/e2e/turn.sh" "$client" "$scene" "$theme" "$dir/$client"
        "$app/e2e/turn.sh" "$client" "$scene" "$theme" "$dir/$client-rerun"
        "$tuidiff" compare "$dir/$client" "$dir/$client-rerun"
      done
      "$tuidiff" compare "$dir/reference" "$dir/candidate"
    done
  done
done
