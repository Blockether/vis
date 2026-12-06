#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "target/keys-slash-focus.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
for scene in keys-slash-focus keys-slash-multiple; do
  export TUIDIFF_SCENARIO="e2e/scenarios/$scene.tuid"
  for theme in dark light; do
    prefix="$out/$scene-$theme"
    for client in reference candidate; do
      "./e2e/$client.sh" session "$theme" "$prefix-$client"
    done
    "$tuidiff" compare "$prefix-reference" "$prefix-candidate"
  done
done
