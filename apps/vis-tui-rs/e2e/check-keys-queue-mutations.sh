#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
export TUIDIFF_WORKSPACE=/tmp/tuidiff-keys-direct/queue TUIDIFF_WORLD="$PWD/e2e/worlds/keys-queue-mutations.json" TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-queue-mutations.tuid"
out=$(mktemp -d target/keys-queue-mutations.XXXXXX)
printf 'Captures: %s\n' "$out"
for theme in dark light; do
  for client in reference candidate; do
    "./e2e/$client.sh" session "$theme" "$out/$theme-$client"
  done
  "${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}" compare "$out/$theme-reference" "$out/$theme-candidate"
done
