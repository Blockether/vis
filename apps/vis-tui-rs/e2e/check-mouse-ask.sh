#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-ask.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Ask PTY artifacts: %s\n' "$out"
export TUIDIFF_WORLD="$PWD/e2e/worlds/error-form.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-ask.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    e2e/"$client.sh" live-canvas "$theme" "$frames"
    cmp "$frames/ask-rest.txt" "$frames/ask-pointer-submit.txt"
    cmp "$frames/ask-rest.txt" "$frames/ask-pointer-cancel.txt"
    grep -Fq 'Could not submit the form.' "$frames/ask-key-submit.txt"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
