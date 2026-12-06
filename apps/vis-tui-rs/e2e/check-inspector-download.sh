#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-download.XXXXXX")
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Artifact download proof: %s\n' "$out"
mkdir -p "$out/bin" "$out/config"
export PATH="$out/bin:$PATH" TUIDIFF_WORKSPACE="$out/project" TUIDIFF_WORLD="$out/session.json"
export TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-cli-download.tuid" XDG_CONFIG_HOME="$out/config"
export TUIDIFF_OPENER_LOG="$out/opener"

cat > "$out/bin/open" <<'SH'
#!/bin/sh
[ "$1" = -R ] && [ -f "$2" ] || exit 1
printf '%s\n' "$2" >> "$TUIDIFF_OPENER_LOG"
SH
cat > "$out/bin/dbus-send" <<'SH'
#!/bin/sh
[ "$6" = org.freedesktop.FileManager1.ShowItems ] || exit 1
printf '%s\n' "$7" >> "$TUIDIFF_OPENER_LOG"
SH
chmod +x "$out/bin/open" "$out/bin/dbus-send"

python3 - "$out" <<'PYTHON'
import io
import json
from pathlib import Path
import sys
import zipfile

root = Path(sys.argv[1])
world = json.loads(Path("e2e/worlds/session.json").read_text())
sid = "c55b6250-1526-4b99-88a5-45eb99d89f51"
id = "9acf5fb6-7312-4957-b4aa-9012cb6a474f"
archive = io.BytesIO()
with zipfile.ZipFile(archive, "w") as z:
    z.writestr(zipfile.ZipInfo("info.txt"), b"Save the archive from the inspector.\n")
payload = archive.getvalue()
(root / "expected.zip").write_bytes(payload)

def add(path, mime, data):
    world["exchanges"].append({
        "request": {"method": "GET", "path": f"/v1/sessions/{sid}{path}"},
        "response": {"status": 200, "type": "http", "headers": [["content-type", mime]], "data": data},
    })

add("/artifacts", "application/json", json.dumps({"artifacts": [
    {"filename": "test-archive.zip", "iteration_id": id, "media_type": "application/zip",
     "size": len(payload), "index": 0, "version": 1},
]}))
add(f"/iterations/{id}/attachments/0", "application/zip", list(payload))
(root / "session.json").write_text(json.dumps(world))
PYTHON

for client in reference candidate; do
  dir="$out/$client downloads"
  printf 'XDG_DOWNLOAD_DIR="%s"\n' "$dir" > "$XDG_CONFIG_HOME/user-dirs.dirs"
  : > "$TUIDIFF_OPENER_LOG"
  "e2e/$client.sh" session dark "$out/$client"
  python3 - "$out" "$dir" <<'PYTHON'
from pathlib import Path
from urllib.parse import unquote
import sys

root, downloads = map(Path, sys.argv[1:])
paths = list((downloads / "Vis Artifacts").glob("*/test-archive.zip"))
assert len(paths) == 1, paths
assert paths[0].read_bytes() == (root / "expected.zip").read_bytes()
assert str(paths[0]) in unquote((root / "opener").read_text())
PYTHON
done
"$tuidiff" compare "$out/reference" "$out/candidate"
