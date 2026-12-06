#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-wheel.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Wheel PTY artifacts: %s\n' "$out"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-wheel-burst.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    e2e/"$client.sh" session "$theme" "$frames" '' --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa
    cmp "$frames/burst-rest.txt" "$frames/burst-cancelled.txt"
    grep -Fq '1 message (C-x b j)' "$frames/burst-up.txt"
    cmp "$frames/burst-rest.txt" "$frames/burst-bottom.txt"
    cmp "$frames/burst-rest.txt" "$frames/burst-reversed.txt"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
