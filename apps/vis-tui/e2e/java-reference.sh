#!/usr/bin/env bash
# Capture the last Clojure client without changing this checkout or the user's Vis state.
set -euo pipefail
[[ $# == 1 ]] || { printf 'Usage: %s OUT\n' "$0" >&2; exit 2; }
repo=$(git rev-parse --show-toplevel)
pin=b300b6221b5b0376515b8cca38e6f85f9dc3dda2
mkdir -p -- "$1"
out=$(cd -- "$1" && pwd -P)
source_dir=$(mktemp -d "${TMPDIR:-/tmp}/vis-java-reference.XXXXXX")
git -C "$repo" archive "$pin" apps/vis-tui packages/vis-contract packages/vis-presentation |
  tar -x -C "$source_dir"
cd -- "$source_dir/apps/vis-tui"
clojure -X:deps prep
TZ=UTC clojure -Sdeps '{:aliases {:capture {:main-opts []}}}' -M:test:capture \
  "$repo/apps/vis-tui/e2e/java-reference.clj" "$out"
printf 'Java source: %s\nFrames: %s\n' "$source_dir" "$out"
