#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "$PWD/target/shared-native-gallery.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
export TUIDIFF_WORKSPACE=/tmp/tuidiff-shared-history/shared-history-project
mkdir -p "$TUIDIFF_WORKSPACE"
export TUIDIFF_WORLD=e2e/worlds/keys-shared-saved-image.json
export TUIDIFF_SCENARIO=e2e/scenarios/keys-shared-native-gallery.tuid
unset TMUX GHOSTTY_RESOURCES_DIR WEZTERM_PANE WARP_SESSION_ID ITERM_SESSION_ID LC_TERMINAL \
  STY TUIDIFF_TERM TUIDIFF_CELL_PIXELS
export TERM_PROGRAM=kitty KITTY_WINDOW_ID=1 TUIDIFF_RAW_OUTPUT=1
for theme in dark light; do
  for client in reference candidate; do
    "./e2e/$client.sh" session "$theme" "$out/$client-$theme"
  done
  "$tuidiff" compare "$out/reference-$theme" "$out/candidate-$theme"
  python3 - "$out/reference-$theme/terminal.raw" "$out/candidate-$theme/terminal.raw" <<'PYTHON'
import re
import sys
from pathlib import Path

# Compare the entire Kitty stream, including its uploaded PNG bytes and cursor addresses.
pattern = rb"(?:\x1b\[\d+;\d+H)?\x1b_G[^\x1b]*\x1b\\"
reference, candidate = [re.findall(pattern, Path(path).read_bytes()) for path in sys.argv[1:]]
assert candidate == reference, (len(candidate), len(reference))
placements = [cmd for cmd in candidate if b"a=p," in cmd]
assert len(placements) == 5, placements
assert [re.search(rb",c=(\d+),r=(\d+)", cmd).groups() for cmd in placements] == [
    (b"24", b"7"), (b"63", b"21"), (b"95", b"21"), (b"63", b"21"), (b"24", b"7")
]
print("Kitty: 5 exact placements and all commands and PNG bytes equal")
PYTHON
done
