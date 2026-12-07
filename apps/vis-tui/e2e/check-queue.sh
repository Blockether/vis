#!/usr/bin/env bash
# Run the queue scenarios against their replay worlds. Each scenario waits for the text
# that it expects, so a scenario that does not finish is a failure.
# Usage: e2e/check-queue.sh OUT [THEME ...]
set -euo pipefail

[[ $# -ge 1 ]] || { printf 'Usage: %s OUT [dark|light ...]\n' "$0" >&2; exit 2; }
app=$(cd -- "$(dirname -- "$0")/.." && pwd -P)
out=$1
[[ "$out" = /* ]] || out="$PWD/$out"
shift
themes=("${@:-dark}")
cd -- "$app"

# name world scenario workspace
scenes=(
  "mouse keys-mouse-queue keys-mouse-queue /tmp/tuidiff-keys-direct/queue"
  "direct keys-queue-direct keys-queue-direct /tmp/tuidiff-keys-direct/queue"
  "mutations keys-queue-mutations keys-queue-mutations /tmp/tuidiff-keys-direct/queue"
  "send-all keys-shared-queue keys-shared-queue /tmp/tuidiff-turn/project"
  "labels keys-shared-queue keys-shared-queue-labels /tmp/tuidiff-turn/project"
  "keys turn-stop keys-queue /tmp/tuidiff-turn/project"
)

has() {
  grep -Fq -- "$2" "$1" || { printf '%s does not show: %s\n' "$1" "$2" >&2; exit 1; }
}

for theme in "${themes[@]}"; do
  for scene in "${scenes[@]}"; do
    read -r name world scenario workspace <<<"$scene"
    dir="$out/$theme/$name"
    # A replay log from an earlier run names an old port.
    rm -rf -- "$dir"
    TUIDIFF_WORLD="e2e/worlds/$world.json" TUIDIFF_SCENARIO="e2e/scenarios/$scenario.tuid" \
      TUIDIFF_WORKSPACE="$workspace" ./e2e/candidate.sh session "$theme" "$dir" >/dev/null
  done
  for scene in turn-stop turn-ctrl-c turn-queued; do
    rm -rf -- "${out:?}/$theme/$scene"
    ./e2e/turn.sh "$scene" "$theme" "$out/$theme/$scene" >/dev/null
  done
  has "$out/$theme/mouse/queue-edit-pointer.txt" "Space mark"
  has "$out/$theme/mouse/queue-send-pointer.txt" "next ▸  Second queued report"
  has "$out/$theme/mouse/queue-all-pointer.txt" "next ▸  First queued report"
  has "$out/$theme/direct/queue-number.txt" "next ▸  Second queued report"
  has "$out/$theme/send-all/send-all-now.txt" "next ▸  Save this for later"
  for log in "$out/$theme"/*/replay-*.log; do
    if grep -Eq 'not recorded: (PATCH .*turns/|POST .*queue/send-now)' "$log"; then
      printf '%s has a queue request that the world did not record\n' "$log" >&2
      exit 1
    fi
  done
done
printf 'Queue scenarios pass: %s\n' "${themes[*]}"
