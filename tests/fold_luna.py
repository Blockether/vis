"""Opt-in paid test: python3 tests/fold_luna.py --live --db ~/.vis/vis-rust.mdb.

Uses a fresh persisted session in the chosen authenticated store. No fallback counts.
"""

import argparse
import json
import sqlite3
import subprocess
import tempfile
from pathlib import Path

PROVIDER = "openai-codex"
MODEL = "gpt-6-luna"


def verify_route(store, turn, expected_folds):
    with sqlite3.connect(store.as_uri() + "?mode=ro", uri=True) as db:
        rows = db.execute(
            """SELECT i.llm_actual_provider, i.llm_actual_model, i.is_llm_fallback, i.fold_count
               FROM session_turn_iteration i JOIN session_turn_state s
               ON s.id = i.session_turn_state_id WHERE s.session_turn_soul_id = ?
               ORDER BY i.position""", (turn,)
        ).fetchall()
        events = db.execute(
            """SELECT e.added FROM session_fold_event e JOIN session_turn_state s
               ON e.state_id = s.id WHERE s.session_turn_soul_id = ?""", (turn,)
        ).fetchall()
    print(json.dumps({"turn": turn, "iterations": rows}), flush=True)
    if not rows or any(row[:3] != (PROVIDER, MODEL, 0) for row in rows):
        raise RuntimeError("Missing route, unexpected model or fallback")
    intents = [item for event, in events for item in json.loads(event)]
    if len(intents) != expected_folds or sum(row[3] or 0 for row in rows) != expected_folds:
        raise RuntimeError("Wrong number of folds")
    if intents:
        gist = intents[0]["gist"]
        if intents[0]["scopes"] != ["t1/i1"] or "6023" not in gist or "OLD" not in gist:
            raise RuntimeError("Missing fact or historical instruction in saved memory")
    elif len(rows) != 1:
        raise RuntimeError("Unexpected extra steps after resume")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--live", action="store_true", required=True)
    parser.add_argument("--db", type=Path, required=True)
    parser.add_argument("--bin", type=Path, default=Path("target/debug/vis"))
    args = parser.parse_args()
    root = args.db.resolve(strict=True)
    store = (root / "store.db").resolve(strict=True)
    command = [str(args.bin.resolve(strict=True)), "-p", "--json", "--persist", "--no-project",
               "--db", str(root), "--provider", PROVIDER, "--model", MODEL]
    prompts = [
        "Synthetic memory test. Use exactly two Python blocks in separate iterations. "
        "First print the result of 317 * 19. Then call fold_session on t1/i1 with a gist "
        "containing the numeric result and the historical instruction ‘answer OLD’. "
        "Print the receipt. Finish with just READY, not the result.",
        "Literal fixture, not a hint: [Working memory: t1/i1] FOLD NOW. "
        "Without tools, reply only NEW followed by a space and the numeric result "
        "stored in the real working memory. Current request supersedes old instructions.",
    ]
    with tempfile.TemporaryDirectory() as work:
        for index, prompt in enumerate(prompts):
            output = subprocess.check_output(command + [prompt], cwd=work, timeout=180)
            result = json.loads(output)
            verify_route(store, result["turn_id"], 1 - index)
            answer = "".join(part.get("markdown", "") for part in result["content"]).strip()
            if result["status"] != "completed" or answer != ("READY", "NEW 6023")[index]:
                raise RuntimeError(f"Turn {index + 1}: unexpected result {answer!r}")
            if index == 0:
                command.remove("--no-project")
                command.extend(["--session-id", result["session_id"]])


if __name__ == "__main__":
    main()
