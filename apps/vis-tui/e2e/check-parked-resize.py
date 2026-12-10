"""Compare a parked 2,000-turn transcript across both height round trips."""

import argparse
import difflib
import json
import os
import re
import subprocess
import tempfile
from pathlib import Path

E2E = Path(__file__).resolve().parent
SESSION = "c55b6250-1526-4b99-88a5-45eb99d89f51"
SNAPS = ("parked", "taller", "back-from-taller", "shorter", "back-from-shorter")


def long_world(path):
    world = json.loads((E2E / "worlds" / "session.json").read_text())
    route = next(
        exchange["request"]["path"]
        for exchange in world["exchanges"]
        if exchange["request"]["path"].endswith(f"/sessions/{SESSION}")
    )
    page = {
        "total": 2000,
        "offset": 0,
        "has_more": False,
        "turns": [
            {
                "type": "turn",
                "turn_id": f"b4fb1dd9-c23d-4c40-a1a0-{i:012}",
                "status": "done",
                "position": i,
                "request_kind": "user",
                "created_at": 1796534322149,
                "request": f"Question {i}",
                "meta_summary": "1.3s",
                "iterations": [],
                "content": [
                    {
                        "type": "prose",
                        "markdown": (
                            f"Turn {i} **Settled**\n\n"
                            f"A marked turn {i} paragraph with Markdown [link](https://example.com) and İ Σ."
                        ),
                    }
                ],
            }
            for i in range(1, 2001)
        ],
    }
    for exchange in world["exchanges"]:
        request, response = exchange["request"], exchange["response"]
        if request["method"] != "GET" or request["path"] not in (
            route,
            f"{route}/transcript",
        ):
            continue
        if request["path"] == route:
            data = json.loads(response["data"])
            data.update(turn_count=2000, answer_count=2000, transcript=page)
        else:
            data = page
        response["data"] = json.dumps(data)
    path.write_text(json.dumps(world))


def replay(root, binary, tuidiff, cols, name):
    scenario = root / f"height-{cols}.tuid"
    scenario.write_text(f"""wait-text "Question 2000" 30000
mouse wheel-up 12 12
wait-text "C-x b j)" 10000
wait-idle 500
snap parked
resize {cols} 32
wait-at -2 3 "reasoning: balanced" 10000
wait-idle 500
snap taller
resize {cols} 24
wait-at -2 3 "reasoning: balanced" 10000
wait-idle 500
snap back-from-taller
resize {cols} 16
wait-at -2 3 "reasoning: balanced" 10000
wait-idle 500
snap shorter
resize {cols} 24
wait-at -2 3 "reasoning: balanced" 10000
wait-idle 500
snap back-from-shorter
keys C-c
wait-exit 0 12000
""")
    out = root / f"{name}-{cols}"
    env = dict(
        os.environ,
        TUIDIFF_BIN=str(tuidiff),
        VIS_TUI_BIN=str(binary),
        TUIDIFF_WORLD=str(root / "world.json"),
        TUIDIFF_SCENARIO=str(scenario),
        TUIDIFF_COLS=str(cols),
        TUIDIFF_ROWS="24",
        TUIDIFF_RAW_OUTPUT="1",
        TUIDIFF_ROOT=str(root / "project"),
        TUIDIFF_GATE_DIR="",
        TUIDIFF_VIS_HOME="",
    )
    frame_dir = out / "frames"
    frame_dir.mkdir(parents=True)
    env["TUIDIFF_FRAME_GRID_DIR"] = str(frame_dir)
    env.pop("VIS_TUI_CLOCK", None)
    run = subprocess.run(
        ["bash", E2E / "candidate.sh", "session", "dark", out], env=env
    )
    if run.returncode and (out / "failure.txt").exists():
        print((out / "failure.txt").read_text())
    run.check_returncode()
    return out


def grid(out, name):
    data = json.loads((out / f"{name}.json").read_text())
    data.pop("source", None)
    data.pop("id", None)
    return data


def frames(out, tuidiff, cols):
    raw = out / "terminal.raw"
    report = subprocess.run(
        [tuidiff, "frames", raw, "--cells", str(cols * 24), "--check", "resize"],
        text=True,
        capture_output=True,
    )
    # The client prints its resume command after leaving the alternate screen.
    summary = json.loads(report.stdout.splitlines()[-1])
    for key in ("empty_frames", "unsynced_clears", "open_frame"):
        assert not summary[key], (out.name, summary)
    begin, end = b"\x1b[?2026h", b"\x1b[?2026l"
    return [chunk.split(end, 1)[0] for chunk in raw.read_bytes().split(begin)[1:]]


def matching_frames(a, b):
    """Count ordered byte-for-byte matches in two frame streams."""
    pairs = difflib.SequenceMatcher(a=a, b=b, autojunk=False).get_matching_blocks()
    return sum(pair.size for pair in pairs)


def coalesce_clears(frames):
    clear = b"\x1b[2J"
    result = []
    for frame in frames:
        while clear * 2 in frame:
            frame = frame.replace(clear * 2, clear)
        result.append(frame)
    return result


def top_row(lines, cols):
    body = (line[: cols - 2].strip() for line in lines[3:])
    return next((line for line in body if line), "")


def frame_grids(out, count):
    paths = sorted((out / "frames").glob("*.json"))
    # The last synchronized-mode reset belongs to terminal teardown, not a frame.
    assert len(paths) == count + 1, (out.name, len(paths), count)
    previous = None
    previous_async = None
    for path in paths[:count]:
        data = grid(path.parent, path.stem)
        styles = data.pop("styles")
        if not data["cursor"]["visible"]:
            data["cursor"] = {"visible": False}
        lines = [
            [(char, styles[style]) for text, style in line for char in text]
            for line in data["lines"]
        ]
        # Git and provider limits are asynchronous. Mask only those two fields;
        # keep the rest of the footer, including its cursor and styles.
        last = "".join(text for text, _ in lines[-1]).strip()
        provider = None
        if last == "Loading limits…" or last.startswith("No provider configured."):
            provider = lines[-1]
            lines[-1] = None
        status = "".join(text for text, _ in lines[-2])
        git_status = None
        git = re.search(r" {2,}(?:No git|git …) *$", status)
        if status.lstrip().startswith("reasoning:") and git:
            start = status.index("  ", status.index("reasoning:"))
            git_status = lines[-2][start:]
            lines[-2] = lines[-2][:start]
        data["lines"] = lines
        async_fields = (provider, git_status)
        # An update to only those fields may emit its own frame in either run.
        async_only = data == previous and async_fields != previous_async
        previous, previous_async = data, async_fields
        if not async_only:
            yield data


def compare(root, main, branch, tuidiff, cols):
    before = replay(root, main, tuidiff, cols, "main")
    after = replay(root, branch, tuidiff, cols, "branch")
    a, b = frames(before, tuidiff, cols), frames(after, tuidiff, cols)
    old_frames = list(frame_grids(before, len(a)))
    new_frames = list(frame_grids(after, len(b)))
    assert len(old_frames) == len(new_frames), (cols, len(old_frames), len(new_frames))
    for i, (old, new) in enumerate(zip(old_frames, new_frames, strict=True), 1):
        assert old == new, f"{cols} cols: cell grid differs at frame {i}"
    print(
        f"{cols} cols: {len(old_frames)} cell grids identical; "
        f"{len(a) - len(old_frames)}/{len(b) - len(new_frames)} async-only frames"
    )
    common = matching_frames(a, b)
    print(
        f"{cols} cols: byte-identical frames {common}/{len(a)} main, {common}/{len(b)} branch"
    )
    # Two adjacent clears in a synchronized frame have the same visible result.
    a, b = [coalesce_clears(stream) for stream in (a, b)]
    same = matching_frames(a, b)
    print(
        f"{cols} cols: after coalescing clears {same}/{len(a)} main, {same}/{len(b)} branch"
    )
    for name in SNAPS:
        old, new = grid(before, name), grid(after, name)
        old_text = (before / f"{name}.txt").read_text().splitlines()
        new_text = (after / f"{name}.txt").read_text().splitlines()
        print(f"{name}: {top_row(old_text, cols)} → {top_row(new_text, cols)}")
        if old != new:
            print("\n".join(difflib.unified_diff(old_text, new_text, "main", "branch")))
            raise AssertionError(f"{cols} cols: {name} differs from main")
    for out in (before, after):
        parked = grid(out, "parked")
        for name in ("back-from-taller", "back-from-shorter"):
            assert grid(out, name) == parked, f"{out.name}: {name} moved"


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("main", type=Path)
    cli.add_argument("branch", type=Path)
    cli.add_argument("tuidiff", type=Path)
    args = cli.parse_args()
    with tempfile.TemporaryDirectory(prefix="tui-parked-") as temp:
        root = Path(temp)
        long_world(root / "world.json")
        for cols in (80, 200):
            compare(
                root,
                args.main.resolve(),
                args.branch.resolve(),
                args.tuidiff.resolve(),
                cols,
            )


if __name__ == "__main__":
    main()
