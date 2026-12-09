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

# name world scenario root
# The worlds record roots in /private/tmp. On Linux, CI makes /private/tmp.
scenes=(
  "mouse keys-mouse-queue keys-mouse-queue /private/tmp/tuidiff-keys-direct/queue"
  "direct keys-queue-direct keys-queue-direct /private/tmp/tuidiff-keys-direct/queue"
  "mutations keys-queue-mutations keys-queue-mutations /private/tmp/tuidiff-keys-direct/queue"
  "send-all keys-shared-queue keys-shared-queue /private/tmp/tuidiff-turn/project"
  "labels keys-shared-queue keys-shared-queue-labels /private/tmp/tuidiff-turn/project"
  "keys turn-stop keys-queue /private/tmp/tuidiff-turn/project"
)

has() {
  grep -Fq -- "$2" "$1" || { printf '%s does not show: %s\n' "$1" "$2" >&2; exit 1; }
}

marked() {
  grep -F -- "$2" "$1" | grep -Fq 'next iter' || { printf '%s: row not marked: %s\n' "$1" "$2" >&2; exit 1; }
}

for theme in "${themes[@]}"; do
  # The scenes do not share state, so they run in parallel. Each one has its own replay gateway.
  pids=()
  dirs=()
  for scene in "${scenes[@]}"; do
    read -r name world scenario root <<<"$scene"
    dir="$out/$theme/$name"
    # A replay log from an earlier run names an old port.
    rm -rf -- "$dir"
    TUIDIFF_WORLD="e2e/worlds/$world.json" TUIDIFF_SCENARIO="e2e/scenarios/$scenario.tuid" \
      TUIDIFF_ROOT="$root" ./e2e/candidate.sh session "$theme" "$dir" >/dev/null &
    pids+=("$!")
    dirs+=("$dir")
  done
  for scene in turn-stop turn-ctrl-c turn-queued; do
    rm -rf -- "${out:?}/$theme/$scene"
    TUIDIFF_ROOT=/private/tmp/tuidiff-turn/project \
      ./e2e/turn.sh "$scene" "$theme" "$out/$theme/$scene" >/dev/null &
    pids+=("$!")
    dirs+=("$out/$theme/$scene")
  done
  bad=()
  for i in "${!pids[@]}"; do
    wait "${pids[$i]}" || bad+=("${dirs[$i]}")
  done
  # Show the end of the replay log, so a request that the world did not record is visible.
  for dir in ${bad[@]+"${bad[@]}"}; do
    printf '%s failed\n' "$dir" >&2
    tail -n 20 -- "$dir"/replay-*.log >&2 || true
  done
  [[ ${#bad[@]} -eq 0 ]] || exit 1
  has "$out/$theme/mouse/queue-edit-pointer.txt" "Space mark"
  marked "$out/$theme/mouse/queue-send-pointer.txt" "Second queued report"
  marked "$out/$theme/mouse/queue-all-pointer.txt" "First queued report"
  marked "$out/$theme/direct/queue-number.txt" "Second queued report"
  marked "$out/$theme/send-all/send-all-now.txt" "Save this for later"
  for log in "$out/$theme"/*/replay-*.log; do
    if grep -Eq 'not recorded: (PATCH .*turns/|POST .*queue/send-now)' "$log"; then
      printf '%s has a queue request that the world did not record\n' "$log" >&2
      exit 1
    fi
  done
done
printf 'Queue scenarios pass: %s\n' "${themes[*]}"
