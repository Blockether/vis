#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "target/keys-slash-focus.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
export TUIDIFF_SCENARIO=e2e/scenarios/keys-slash-focus.tuid
for theme in dark light; do
  for client in reference candidate; do
    "./e2e/$client.sh" session "$theme" "$out/$theme-$client"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
