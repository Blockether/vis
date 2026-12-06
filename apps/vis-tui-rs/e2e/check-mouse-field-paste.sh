#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-field.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Field PTY artifacts: %s\n' "$out"

for theme in dark light; do
  for field in project form; do
    args=()
    case $field in
      project) world=keys-mouse-project-paste ;;
      form) world=error-form; args=("" --session-id a43e2fd6-ecf0-4202-8aca-dbfc0e447496) ;;
    esac
    for client in reference candidate; do
      TUIDIFF_COLS=120 TUIDIFF_ROWS=40 TUIDIFF_WORLD="$PWD/e2e/worlds/$world.json" \
        TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-$field-paste.tuid" \
        "e2e/$client.sh" session "$theme" "$out/$theme-$field-$client" "${args[@]}"
    done
    "$tuidiff" compare "$out/$theme-$field-reference" "$out/$theme-$field-candidate"
  done
done
