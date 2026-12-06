#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-attachment-paste.XXXXXX")
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Attachment paste PTY artifacts: %s\n' "$out"
export TUIDIFF_WORKSPACE="$out/project" TUIDIFF_WORLD="$out/world.json"
export TUIDIFF_SCENARIO="$out/attachment-paste.tuid"
export TUIDIFF_CLIPBOARD="$out/clipboard.png"
mkdir -p "$out/bin" "$TUIDIFF_WORKSPACE" "$out/outside"
python3 - "$out" <<'PY'
import base64
import json
from pathlib import Path
import shutil
import sys

out = Path(sys.argv[1])
for file, encoded in (
    ("project/drop image.png", "iVBORw0KGgoAAAANSUhEUgAAAAQAAAADCAIAAAA7ljmRAAAAEElEQVR4nGMQm2APRww4OQDPjQq9zCSwQgAAAABJRU5ErkJggg=="),
    ("clipboard.png", "iVBORw0KGgoAAAANSUhEUgAAAAQAAAADCAIAAAA7ljmRAAAAEElEQVR4nGPwzueBIwacHAC4FwlJgygU5AAAAABJRU5ErkJggg=="),
):
    (out / file).write_bytes(base64.b64decode(encoded))
world = json.loads(Path("e2e/worlds/session.json").read_text().replace(
    "/private/tmp/tuidiff-slice/project", str(out / "project"),
))
capabilities = {"features": {"attachments": {
    "enabled": True, "max_files": 5, "media_types": ["image/png", "video/mp4"],
    "max_file_bytes": 1024, "max_video_bytes": 1048576,
}}}
video = out / "outside" / "drop video.mp4"
shutil.copyfile(Path("golden/media/inputs/moving-bar.mp4"), video)
scenario = Path("e2e/scenarios/term-attachment-paste.tuid").read_text()
scenario += f'\npaste "{video.as_uri()}"\nwait-text "drop video.mp4" 10000\n'
scenario += 'wait-idle 500\nsnap staged-outside-video\n'
(out / "attachment-paste.tuid").write_text(scenario)
world["exchanges"].append({
    "request": {"path": "/v1/capabilities", "method": "GET"},
    "response": {"status": 200, "headers": [["content-type", "application/json"]],
                 "type": "http", "data": json.dumps(capabilities)},
})
(out / "world.json").write_text(json.dumps(world))
PY

# The first helper returns non-PNG bytes. The next helper returns the fixture.
# Neither client reads the desktop clipboard in this check.
cat >"$out/bin/pngpaste" <<'SH'
#!/bin/sh
printf 'pngpaste %s\n' "$*" >>"$TUIDIFF_HELPERS"
printf 'not a PNG'
SH
cat >"$out/bin/wl-paste" <<'SH'
#!/bin/sh
printf 'wl-paste %s\n' "$*" >>"$TUIDIFF_HELPERS"
exec /bin/cat "$TUIDIFF_CLIPBOARD"
SH
chmod +x "$out/bin/pngpaste" "$out/bin/wl-paste"
export PATH="$out/bin:$PATH"
for client in reference candidate; do
  TUIDIFF_HELPERS="$out/$client.helpers" e2e/"$client.sh" session dark "$out/$client"
done
printf 'pngpaste -\nwl-paste --type image/png\n' >"$out/expected.helpers"
cmp "$out/expected.helpers" "$out/reference.helpers"
cmp "$out/expected.helpers" "$out/candidate.helpers"
"$tuidiff" compare "$out/reference" "$out/candidate"
