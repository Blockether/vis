#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
if [[ $# -eq 0 ]]; then set -- focus rows actions groups star help inspection project new-project lifecycle; fi
mkdir -p target
out=$(mktemp -d "target/sidebar.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-target/debug/tuidiff}

capture() (
  client=$1 theme=$2 path=$3 world=$4 mode=$5
  if [[ -z "$world" ]]; then
    "e2e/$client.sh" "$mode" "$theme" "$path"
    exit
  fi
  mkdir -p "$path"
  "$tuidiff" gateway replay "$world" --port 0 >"$path/gateway.log" 2>&1 &
  gateway=$!
  trap 'kill "$gateway" 2>/dev/null || true; wait "$gateway" 2>/dev/null || true' EXIT
  address=''
  for ((i=0; i<100; i++)); do
    if [[ -s "$path/gateway.log" ]] && read -r marker address <"$path/gateway.log" && [[ "$marker" = Gateway: ]]; then break; fi
    address=''
    kill -0 "$gateway" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$address" ]] || { cat "$path/gateway.log" >&2; exit 1; }
  "e2e/$client.sh" "$mode" "$theme" "$path" "$address"
)

for name in "$@"; do
  mode=session save_artifacts=0
  case "$name" in
    focus) reference='' candidate='' ;;
    panel) reference='' candidate='' mode=live-canvas ;;
    help) reference=e2e/worlds/keys-sidebar-rows.json candidate=e2e/worlds/keys-sidebar-rows.json ;;
    rows|actions|star) reference="e2e/worlds/keys-sidebar-$name.json" candidate="e2e/worlds/keys-sidebar-$name.json" ;;
    # The clients send a different number of conditional reads between writes.
    groups|inspection|project|lifecycle) reference="e2e/worlds/keys-sidebar-$name.json" candidate="e2e/worlds/keys-sidebar-$name-rust.json" ;;
    new-project) reference=e2e/worlds/keys-sidebar-new-project.json candidate=e2e/worlds/keys-sidebar-new-project-rust.json ;;
    export|import) reference=e2e/worlds/keys-sidebar-import.json candidate=e2e/worlds/keys-sidebar-import-rust.json save_artifacts=1 ;;
    *) printf 'Unknown sidebar scenario: %s\n' "$name" >&2; exit 2 ;;
  esac
  export TUIDIFF_SCENARIO="e2e/scenarios/keys-sidebar-$name.tuid"
  for theme in dark light; do
    export TUIDIFF_SAVE_ARTIFACTS=$save_artifacts
    capture reference "$theme" "$out/$name-$theme-reference" "$reference" "$mode"
    capture candidate "$theme" "$out/$name-$theme-rust" "$candidate" "$mode"
    "$tuidiff" compare "$out/$name-$theme-reference" "$out/$name-$theme-rust"
    if [[ "$save_artifacts" = 1 ]]; then
      file="home/Downloads/Vis Artifacts/audit-the-sample-0d3140a1.json"
      cmp -- "$out/$name-$theme-reference/$file" "$out/$name-$theme-rust/$file"
    fi
  done
done
