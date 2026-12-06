#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-settings.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Settings PTY artifacts: %s\n' "$out"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-settings.tuid"
for theme in dark light; do
  for client in reference candidate; do
    frames="$out/$theme-$client"
    e2e/"$client.sh" session "$theme" "$frames"
    cmp "$frames/settings-rest.txt" "$frames/settings-press.txt"
    cmp "$frames/settings-drag.txt" "$frames/settings-release.txt"
    cmp "$frames/settings-rest.txt" "$frames/settings-toc.txt"
    grep -Fq 'Bash commands' "$frames/settings-drag.txt"
    if grep -Fq 'Search settings…' "$frames/settings-closed.txt"; then exit 1; fi
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
