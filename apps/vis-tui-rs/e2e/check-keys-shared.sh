#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
if [[ $# -eq 0 ]]; then set -- groups fork team transfer move metrics import queue queue-labels model model-settings verbosity codex new live-panel; fi
mkdir -p target
out=$(mktemp -d "target/keys-shared.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
for scene in "$@"; do
  mode=session
  candidate_world=
  cols=${TUIDIFF_COLS:-120}
  workspace=${TUIDIFF_WORKSPACE:-/tmp/tuidiff-slice/project}
  case "$scene" in
    groups) world=e2e/worlds/palette-groups.json ;;
    fork) world=e2e/worlds/palette-saved-fork.json ;;
    team) mode=team-dock; world=e2e/worlds/team-dock.json ;;
    move) world=e2e/worlds/keys-shared-move.json
      candidate_world=e2e/worlds/keys-shared-move-rust.json
      workspace=${TUIDIFF_TRANSFER_WORKSPACE:-/tmp/tuidiff-shared-sessions/project} ;;
    metrics) world=e2e/worlds/keys-shared-metrics.json
      workspace=${TUIDIFF_TRANSFER_WORKSPACE:-/tmp/tuidiff-shared-sessions/project} ;;
    import) world=e2e/worlds/palette-import.json ;;
    codex) world=e2e/worlds/keys-shared-codex.json
      workspace=${TUIDIFF_TRANSFER_WORKSPACE:-/tmp/tuidiff-shared-sessions/project}; cols=160 ;;
    model|model-settings|verbosity|new)
      world="e2e/worlds/keys-shared-${scene%-settings}.json"
      workspace=${TUIDIFF_TRANSFER_WORKSPACE:-/tmp/tuidiff-shared-sessions/project} ;;
    live-panel) world=e2e/worlds/keys-session-apps.json
      workspace=/tmp/tuidiff-keys-apps/project ;;
    queue|queue-labels) world=e2e/worlds/keys-shared-queue.json
      workspace=${TUIDIFF_TURN_WORKSPACE:-/tmp/tuidiff-turn/project} ;;
    transfer) world=e2e/worlds/keys-shared-transfer.json
      workspace=${TUIDIFF_TRANSFER_WORKSPACE:-/tmp/tuidiff-shared-sessions/project} ;;
    *) printf 'Unknown shared chord scene: %s\n' "$scene" >&2; exit 2 ;;
  esac
  export TUIDIFF_WORLD="$world"
  export TUIDIFF_SCENARIO="e2e/scenarios/keys-shared-$scene.tuid"
  for theme in dark light; do
    if [[ "$scene" == model-settings || "$scene" == verbosity ]]; then
      for client in reference candidate; do
        TUIDIFF_COLS=160 TUIDIFF_SCENARIO="e2e/scenarios/keys-shared-$scene-$client.tuid" \
          TUIDIFF_WORKSPACE="$workspace" "./e2e/$client.sh" "$mode" "$theme" "$out/$scene-$theme-$client"
      done
      # The reference does not refresh these chips after the settings change.
      # Both clients assert their expected text. There is no equality check here.
      continue
    elif [[ "$scene" == transfer ]]; then
      config="$PWD/$out/xdg"
      mkdir -p -- "$config"
      printf 'XDG_DOWNLOAD_DIR="%s/downloads"\n' "$config" >"$config/user-dirs.dirs"
      exported="$config/downloads/Vis Artifacts/audit-the-sample-0d3140a1.vissnap"
      saved="$out/$scene-$theme-reference.vissnap"
      XDG_CONFIG_HOME="$config" TUIDIFF_WORKSPACE="$workspace" \
        ./e2e/reference.sh "$mode" "$theme" "$out/$scene-$theme-reference"
      test -s "$exported"
      mv -- "$exported" "$saved"
      XDG_CONFIG_HOME="$config" TUIDIFF_WORKSPACE="$workspace" \
        ./e2e/candidate.sh "$mode" "$theme" "$out/$scene-$theme-candidate"
      cmp -- "$saved" "$exported"
      mv -- "$exported" "$out/$scene-$theme-candidate.vissnap"
    elif [[ "$scene" == import ]]; then
      for client in reference candidate; do
        TUIDIFF_SAVE_ARTIFACTS=1 TUIDIFF_WORKSPACE="$workspace" \
          "./e2e/$client.sh" "$mode" "$theme" "$out/$scene-$theme-$client"
      done
      file="home/Downloads/Vis Artifacts/audit-the-sample-0d3140a1.json"
      cmp -- "$out/$scene-$theme-reference/$file" "$out/$scene-$theme-candidate/$file"
    elif [[ "$scene" == queue-labels ]]; then
      # An incremental Clojure paint can append the live fold after the queue hit.
      # Use full paint order to test the fold and queue labels together.
      for client in reference candidate; do
        VIS_FORCE_FULL_FRAME=1 TUIDIFF_COLS="$cols" TUIDIFF_WORKSPACE="$workspace" \
          "./e2e/$client.sh" "$mode" "$theme" "$out/$scene-$theme-$client"
      done
    else
      TUIDIFF_COLS="$cols" TUIDIFF_WORKSPACE="$workspace" ./e2e/reference.sh "$mode" "$theme" "$out/$scene-$theme-reference"
      TUIDIFF_WORLD="${candidate_world:-$world}" TUIDIFF_COLS="$cols" TUIDIFF_WORKSPACE="$workspace" \
        ./e2e/candidate.sh "$mode" "$theme" "$out/$scene-$theme-candidate"
    fi
    "$tuidiff" compare "$out/$scene-$theme-reference" "$out/$scene-$theme-candidate"
  done
done
