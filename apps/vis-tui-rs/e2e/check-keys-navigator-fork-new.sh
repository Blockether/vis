#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
case ${1:-fork-new} in
  fork-new)
    scene=keys-navigator-fork-new world=keys-navigator-fork-new
    recorded=/private/tmp/tuidiff-keys-nav/project ;;
  group)
    scene=keys-shared-new-navigator world=keys-shared-new
    recorded=/private/tmp/tuidiff-shared-sessions/project ;;
  *) printf 'Usage: %s [fork-new|group]\n' "$0" >&2; exit 2 ;;
esac
out=$(mktemp -d "target/$scene.XXXXXX")
export TUIDIFF_WORKSPACE="$PWD/$out/project"
export TUIDIFF_WORLD="$PWD/e2e/worlds/$world.json" TUIDIFF_SCENARIO="$PWD/e2e/scenarios/$scene.tuid"
printf 'Captures: %s\n' "$out"
# Create requests contain the physical project path, including on Linux.
mkdir -p "$TUIDIFF_WORKSPACE"
physical=$(cd "$TUIDIFF_WORKSPACE" && pwd -P)
if [[ "$physical" != "$recorded" ]]; then
  python3 - "$TUIDIFF_WORLD" "$out/world.json" "$recorded" "$physical" <<'PYTHON'
from pathlib import Path
from sys import argv
from urllib.parse import quote

source, target, recorded, physical = argv[1:]
text = Path(source).read_text()
for depth in (0, 1, 2, 4):
    separator = "\\" * depth + "/"
    text = text.replace(recorded.replace("/", separator), physical.replace("/", separator))
text = text.replace(quote(recorded, safe=""), quote(physical, safe=""))
Path(target).write_text(text)
PYTHON
  export TUIDIFF_WORLD="$PWD/$out/world.json"
fi
for theme in dark light; do
  for client in reference candidate; do
    "./e2e/$client.sh" session "$theme" "$out/$theme-$client"
  done
  "${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}" compare "$out/$theme-reference" "$out/$theme-candidate"
done
