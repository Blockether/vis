#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-term-cli.XXXXXX")
out=$(cd -- "$out" && pwd -P)
export TUIDIFF_WORKSPACE="$out/project"
mkdir -p -- "$TUIDIFF_WORKSPACE"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Terminal and CLI artifacts: %s\n' "$out"

check() {
  local mode=$1 scenario=$2
  shift 2
  local world="$out/$scenario.json"
  python3 - "$TUIDIFF_WORKSPACE" "e2e/worlds/$mode.json" "$world" "$scenario" <<'PY'
import json
from pathlib import Path
import sys

workspace, source, target, scenario = sys.argv[1:]
old = "/private/tmp/tuidiff-slice/project"

def move(value):
    if isinstance(value, str):
        return value.replace(old, workspace)
    if isinstance(value, list):
        return [move(item) for item in value]
    if isinstance(value, dict):
        return {key: move(item) for key, item in value.items()}
    return value

world = move(json.loads(Path(source).read_text()))
exchanges = world["exchanges"]


def http(method, path, data, *, query=(), body=None, status=200):
    request = {"method": method, "path": path}
    if query:
        request["query"] = sorted(query)
    if body is not None:
        request["body"] = json.dumps(body, separators=(",", ":"), sort_keys=True)
    exchanges.append({"request": request, "response": {
        "status": status, "headers": [["content-type", "application/json"]],
        "type": "http", "data": json.dumps(data),
    }})


if scenario in {"cli-saved-prefix", "cli-missing-prefix", "cli-continue-saved", "cli-resume", "cli-saved-tools", "cli-saved-tools-ok", "term-dialog-paste"}:
    rows = json.loads(next(e["response"]["data"] for e in exchanges
                           if e["request"]["path"] == "/v1/sessions/actions/search"))["sessions"]
    scratch = next(row for row in rows if row["id"].startswith("c55b6250"))
    saved = next(row for row in rows if row["id"].startswith("0d3140a1"))
    if scenario == "term-dialog-paste":
        http("GET", "/v1/sessions/actions/search", {
            "query": "Scratch", "sessions": [scratch], "total": 1,
            "limit": 60, "next_cursor": None, "has_more": False,
        }, query=[("archived", "include"), ("limit", "60"), ("q", "Scratch")])
    for prefix, matches in (("c55b6250", [scratch]), ("missing", [])):
        http("GET", "/v1/sessions", {"sessions": matches, "total": len(matches)},
             query=[("limit", "2"), ("id_prefix", prefix)])
    http("GET", "/v1/sessions", {"sessions": [saved, scratch], "total": 2},
         query=[("limit", "10")])
    http("GET", "/v1/sessions", {"sessions": [dict(scratch, title="Untitled"), scratch, saved], "total": 3},
         query=[("limit", "15")])

if scenario in {"cli-new-options", "cli-new-env"}:
    request = next(e["request"] for e in exchanges
                   if e["request"]["method"] == "POST" and e["request"]["path"] == "/v1/sessions")
    body = json.loads(request["body"])
    if scenario == "cli-new-options":
        body.update(runtime_id="babashka", sources=[], extensions=["clj"], tools=["-clj.format"])
    else:
        body.update(runtime_id="python", sources=["global"], extensions=[], tools=["-py.lint"])
    request["body"] = json.dumps(body)

if scenario == "term-wrapped-selection":
    answer = ("The answer is four. The four green lamps across the room light our path. "
              "We count each lamp again from left toward the right. Each of the four lamps works tonight.")
    for exchange in exchanges:
        request = exchange["request"]
        if request["path"].endswith("0d3140a1-36fd-4e2f-a014-d0264ca9e0aa/transcript"):
            data = exchange["response"]["data"]
            assert data.count("The answer is **four**.") == 1
            exchange["response"]["data"] = data.replace("The answer is **four**.", answer)

if scenario in {"cli-saved-tools", "cli-saved-tools-ok"}:
    tools = ["test.copy-a", "-test.copy-b"]
    rejected = scenario == "cli-saved-tools"
    response = {"error": {"message": "Fixture rejected the tool list"}} if rejected else dict(scratch, tools=tools)
    http("PATCH", "/v1/sessions/" + scratch["id"], response,
         status=422 if rejected else 200, body={"tools": tools})

if scenario == "cli-resume":
    old_id = scratch["id"]
    new_id = "f4271072-0468-43db-a468-965968232844"
    fresh = "Fresh from resume"
    for exchange in list(exchanges):
        request = exchange["request"]
        query = dict(request.get("query", ()))
        if request["method"] == "GET" and (f"/sessions/{old_id}" in request["path"]
                or query.get("context_session_id") == old_id
                or query.get("sids") == old_id + ":0"):
            exchanges.append(json.loads(json.dumps(exchange).replace(old_id, new_id).replace("Scratch pad", fresh)))
    detail = next(e for e in exchanges if e["request"]["path"] == f"/v1/sessions/{new_id}")
    http("POST", "/v1/sessions", json.loads(detail["response"]["data"]),
         query=[("include", "resume")],
         body={"channel": "tui", "root": workspace, "idempotency_key": "fixture"})
    for exchange in exchanges:
        req = exchange["request"]
        if req["path"] == "/v1/sessions/actions/search" and dict(req.get("query", ())).get("q") == "":
            data = json.loads(exchange["response"]["data"])
            row = dict(scratch, title=fresh, id=new_id)
            data["sessions"].insert(0, row)
            data["total"] += 1
            exchange["response"]["data"] = json.dumps(data)

Path(target).write_text(json.dumps(world))
PY
  for client in reference candidate; do
    local steps="$scenario"
    if [[ "$scenario" = cli-new-options || "$scenario" = cli-new-env ]]; then
      steps=cli-continue
    elif [[ "$scenario" = cli-saved-tools-ok ]]; then
      steps=cli-saved-prefix
    elif [[ "$scenario:$client" = cli-continue-saved:reference ]]; then
      steps=cli-continue-reference
    fi
    TUIDIFF_MOUSE_COPY="$out/$client-$scenario/mouse-copy.txt" \
      TUIDIFF_SCENARIO="e2e/scenarios/$steps.tuid" TUIDIFF_WORLD="$world" \
      TUIDIFF_RAW_OUTPUT=1 "e2e/$client.sh" "$mode" dark "$out/$client-$scenario" '' "$@"
  done
  local ref="$out/reference-$scenario" rust="$out/candidate-$scenario"
  if [[ "$scenario" = cli-continue-saved ]]; then
    grep -Fxq 'Gateway: not recorded: POST /v1/sessions' "$ref/replay-session.log"
    grep -Fq 'Sample result' "$rust/continue-with-session.txt"
    printf 'Continue: Rust reopens the saved result; reference tries to create a fresh session.\n'
  elif [[ "$scenario" = cli-saved-tools ]]; then
    for raw in "$ref/terminal.raw" "$rust/terminal.raw"; do
      grep -Fq -- '--tools: Fixture rejected the tool list' "$raw"
    done
    printf 'Saved tools: both clients send the expected PATCH and report its rejection.\n'
  elif [[ "$scenario" = cli-missing-prefix ]]; then
    python3 - "$ref/terminal.raw" "$rust/terminal.raw" <<'PY'
from pathlib import Path
import sys

prefix = b"vis-agent: Session not found: missing"
expected = (
    prefix + b"\n\nAvailable sessions (most recent first):\n"
    b"  0d3140a1  Audit the sample\n  c55b6250  Scratch pad\n\n"
    b"Use the 8-char prefix or full UUID with --session-id.\n"
)
for file in sys.argv[1:]:
    data = Path(file).read_bytes().replace(b"\r\n", b"\n")
    assert data.count(prefix) == 1 and data.endswith(expected), (file, data[-1024:])
print("Missing-session diagnostic and exit code match.")
PY
  else
    "$tuidiff" compare "$ref" "$rust"
    if [[ "$scenario" = cli-new-options || "$scenario" = cli-new-env ]]; then
      if grep -Fq 'not recorded: POST /v1/sessions' "$ref/replay-empty.log" "$rust/replay-empty.log"; then
        printf 'The fresh session POST does not match the launch options.\n' >&2
        return 1
      fi
    elif [[ "$scenario" = cli-saved-tools-ok ]]; then
      if grep -Fq 'not recorded: PATCH /v1/sessions/' "$ref/replay-session.log" "$rust/replay-session.log"; then
        printf 'The saved session PATCH does not match the tool list.\n' >&2
        return 1
      fi
    elif [[ "$scenario" = term-mouse-selection ]]; then
      cmp "$ref/mouse-copy.txt" "$rust/mouse-copy.txt"
      test "$(cat "$rust/mouse-copy.txt")" = 'The answer'
    elif [[ "$scenario" = term-wrapped-selection ]]; then
      cmp "$ref/mouse-copy.txt" "$rust/mouse-copy.txt"
      grep -Fxq 'toward the right. Each of the four lamps works tonight.' "$rust/mouse-copy.txt"
    elif [[ "$scenario" = term-scrollbar ]]; then
      grep -Fq 'Show the sample result.' "$rust/track-at-top.txt"
      if cmp -s "$rust/track-at-top.txt" "$rust/track-at-bottom.txt"; then
        printf 'The scrollbar track press did not change the view.\n' >&2
        return 1
      fi
      cmp "$rust/track-at-bottom.txt" "$rust/thumb-drag.txt"
    elif [[ "$scenario" = keys-terminal-wide ]]; then
      python3 - "$ref/terminal.raw" "$rust/terminal.raw" <<'PY'
from pathlib import Path
import sys

for path in sys.argv[1:]:
    body = Path(path).read_bytes()
    assert b";2;15;17;23m" in body and all(c.encode() in body for c in "北海道"), path
PY
    elif [[ "$scenario" = term-system-theme ]]; then
      python3 - "$ref/terminal.raw" "$rust/terminal.raw" <<'PY'
from pathlib import Path
import sys

for file in sys.argv[1:]:
    data = Path(file).read_bytes()
    assert b"\x1b]11;?\x1b\\" in data and b"\x1b[?2031h" in data, file
    assert b"\x1b[?1004h" not in data, file
    begin, end = b"\x1b[?2026h", b"\x1b[?2026l"
    frames = data.split(begin)
    assert end not in frames[0]
    assert all(frame.count(end) == 1 for frame in frames[1:]), file
    assert any(b"Draft through theme changes" in frame.split(end)[0] for frame in frames[1:]), file
    # The PTY answers OSC 11 but not DSR 996. Keep the emulator defaults.
    assert b"\x1b]111\x07" in data and b"\x1b]112\x07" in data, file
    assert b"\x1b]11;rgb:" not in data and b"\x1b]12;rgb:" not in data, file
print("Both clients bracket the draft repaint and preserve default colors after a polled start.")
PY
    fi
  fi
}

if (($# == 0)); then
  set -- term-paste-resize term-fragmented-paste term-paste-sequence term-dialog-paste term-modified-keys \
    term-system-theme term-mouse-selection term-wrapped-selection term-scrollbar cli-continue cli-saved-prefix cli-missing-prefix \
    cli-continue-saved cli-resume cli-saved-tools cli-saved-tools-ok cli-new-options cli-new-env
fi
for scenario in "$@"; do
  case "$scenario" in
    term-paste-resize|term-fragmented-paste|term-paste-sequence|term-dialog-paste|term-modified-keys|term-system-theme|term-focus-reports) check session "$scenario" ;;
    term-mouse-selection|term-wrapped-selection)
      mkdir -p "$out/mouse-helpers"
      printf '#!/bin/sh\nexec /bin/cat >"$TUIDIFF_MOUSE_COPY"\n' >"$out/mouse-helpers/pbcopy"
      chmod +x "$out/mouse-helpers/pbcopy"
      PATH="$out/mouse-helpers:$PATH" check session "$scenario" --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa
      ;;
    keys-terminal-wide) TUIDIFF_COLORTERM= check session "$scenario" ;;
    term-scrollbar|keys-terminal-resize) check session "$scenario" --session-id 0d3140a1-36fd-4e2f-a014-d0264ca9e0aa ;;
    cli-continue) check empty "$scenario" --continue ;;
    cli-saved-prefix) check session "$scenario" --session-id c55b6250 ;;
    cli-missing-prefix) check session "$scenario" --session-id missing ;;
    cli-continue-saved) check session "$scenario" --continue ;;
    cli-resume) check session "$scenario" --resume ;;
    cli-new-options)
      VIS_RUNTIME=python VIS_SOURCES=global VIS_EXTENSIONS=none VIS_TOOLS=-py.lint \
        check empty "$scenario" --runtime babashka --vanilla --extensions clj --tools -clj.format
      ;;
    cli-new-env)
      VIS_RUNTIME=python VIS_SOURCES=global VIS_EXTENSIONS=none VIS_TOOLS=-py.lint check empty "$scenario"
      ;;
    cli-saved-tools|cli-saved-tools-ok) check session "$scenario" --session-id c55b6250 --tools test.copy-a,-test.copy-b ;;
    *) printf 'Unknown terminal or CLI scenario: %s\n' "$scenario" >&2; exit 2 ;;
  esac
done
