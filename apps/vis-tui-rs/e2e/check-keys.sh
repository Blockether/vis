#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
if [[ $# -eq 0 ]]; then set -- navigation slash; fi
mkdir -p target
out=$(mktemp -d "target/keys.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-target/debug/tuidiff}
for name in "$@"; do
  case "$name" in navigation|slash|sidebar|palette-conversation|palette-session|palette-fork-transfer|palette-aliases) ;; *) exit 2 ;; esac
  export TUIDIFF_SCENARIO="e2e/scenarios/keys-$name.tuid"
  for theme in dark light; do
    ref="$out/$name-$theme-reference"
    rust="$out/$name-$theme-rust"
    ./e2e/reference.sh session "$theme" "$ref"
    ./e2e/candidate.sh session "$theme" "$rust"
    "$tuidiff" compare "$ref" "$rust"
  done
done
