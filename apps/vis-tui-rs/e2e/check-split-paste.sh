#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-split-paste.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
printf 'Split paste PTY artifacts: %s\n' "$out"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-split-paste.tuid"
for client in reference candidate; do
  e2e/"$client.sh" session dark "$out/$client"
done
# The reference decoder times out on the partial CSI and inserts the remaining
# marker bytes into the draft. Rust keeps the partial CSI until it is complete.
python3 - "$out" <<'PYTHON'
from pathlib import Path
import sys

root = Path(sys.argv[1])
for client, expected in (("reference", "200~Fragment201~"), ("candidate", "Fragment")):
    rows = (root / client / "split-paste-markers.txt").read_text().splitlines()
    assert rows[-4].strip() == expected, (client, rows[-4], expected)
print("Split markers: the reference inserts marker bytes; Rust inserts only the payload")
PYTHON
