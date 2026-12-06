#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "$PWD/target/shared-produced-file.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
export TUIDIFF_WORKSPACE=/tmp/tuidiff-shared-artifact/shared-artifact-project
mkdir -p "$out/bin" "$TUIDIFF_WORKSPACE"
export TUIDIFF_WORLD=e2e/worlds/keys-shared-produced-file.json
case "${1:-keys}" in
  keys) export TUIDIFF_SCENARIO=e2e/scenarios/keys-shared-produced-file.tuid ;;
  mouse) export TUIDIFF_SCENARIO=e2e/scenarios/keys-mouse-produced-file.tuid ;;
  *) printf 'Expected keys or mouse\n' >&2; exit 2 ;;
esac
printf 'Produced text.\n' >"$out/note.txt"
export VIS_TEST_NOTE="$out/note.txt"
cat >"$out/bin/open" <<'OPEN'
#!/bin/sh
set -eu
[ "$#" -eq 1 ]
[ "${1##*/}" = note.txt ]
cmp "$VIS_TEST_NOTE" "$1"
printf '%s\n' "$1" >>"$VIS_TEST_OPENED"
OPEN
chmod +x "$out/bin/open"
for cmd in xdg-open wslview gio kde-open5 gnome-open explorer.exe; do
  ln -s open "$out/bin/$cmd"
done
export PATH="$out/bin:$PATH"
for theme in dark light; do
  for client in reference candidate; do
    export TUIDIFF_GATE_DIR="$out/gates-$client-$theme"
    mkdir -p "$TUIDIFF_GATE_DIR"
    export VIS_TEST_OPENED="$out/$client-$theme.opened"
    "./e2e/$client.sh" session "$theme" "$out/$client-$theme"
    test "$(wc -l <"$VIS_TEST_OPENED")" -eq 1
  done
  "$tuidiff" compare "$out/reference-$theme" "$out/candidate-$theme"
done
