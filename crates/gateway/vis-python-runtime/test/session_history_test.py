"""read_session prints a short index; handles read whole texts on demand."""

import asyncio
import json
import pickle
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "resources/vis-python"))

import session_bindings  # noqa: E402
import session_history as history  # noqa: E402


def text(ref, body):
    return {"$text": {"ref": ref, "chars": len(body), "preview": body[:160]}}


BODIES = {"out": "x" * 3000 + "END", "ans": "Pushed 042e58f8b", "req": "Fix /tmp"}


def turn(position, blocks=2):
    return {
        "position": position,
        "id": f"t{position}",
        "status": "done",
        "duration_ms": 4000,
        "request": text("req", BODIES["req"]),
        "answer": text("ans", BODIES["ans"]),
        "iterations": [
            {
                "position": 1,
                "id": "i1",
                "status": "done",
                "model": "glm-5.3",
                "blocks": [
                    {
                        "position": b,
                        "id": f"b{b}",
                        "code": text("req", "print(1)"),
                        "stdout": text("out", BODIES["out"]),
                        "error": None,
                        "shells": [
                            {
                                "name": "bash-1",
                                "state": "exited",
                                "exit": 101,
                                "output": text("ans", "cargo test"),
                            }
                        ],
                    }
                    for b in range(1, blocks + 1)
                ],
                "routing": [
                    {
                        "kind": "provider-fallback",
                        "from_model": "glm-5.3",
                        "to_model": "kimi-k2",
                        "reason": "rate-limit",
                        "error": "429",
                    }
                ],
            }
        ],
    }


def summary(position):
    """A turn of an index without a range: counts, no blocks."""
    row = {k: v for k, v in turn(position).items() if k != "iterations"}
    row.update(
        iteration_count=12,
        block_count=11,
        failed_block_count=2,
        error=text("ans", "uv: not found"),
    )
    return row


def index(turns):
    return {
        "session": {
            "id": "13c8f949-37e1",
            "title": "Fix /tmp",
            "channel": "tui",
            "model": "glm-5.3",
            "turn_count": len(turns),
        },
        "turns": turns,
    }


def reader(calls):
    """A read_text that serves BODIES in parts of 1000 characters."""

    async def read(args):
        calls.append(args)
        body = BODIES[args["ref"]]
        start = args["from"]
        end = start + 1000
        return {"text": body[start:end], "next": end if end < len(body) else None}

    return read


async def done(value):
    return value


class HistoryTest(unittest.TestCase):
    def setUp(self):
        self.calls = []
        history.install(reader(self.calls))

    def tearDown(self):
        history.install(None)

    def test_texts_read_whole_through_parts(self):
        s = asyncio.run(history.read(done(index([turn(1)]))))
        out = s.turns[0].iterations[0].blocks[0].stdout
        self.assertEqual(out.chars, 3003)
        self.assertEqual(asyncio.run(out.read()), BODIES["out"])
        self.assertEqual([c["from"] for c in self.calls], [0, 1000, 2000, 3000])
        # The reply names its session once; each read sends it with the short ref.
        self.assertEqual({c["session_id"] for c in self.calls}, {"13c8f949-37e1"})
        # Still plain data underneath.
        self.assertEqual(json.loads(json.dumps(s))["turns"][0]["position"], 1)
        self.assertEqual(pickle.loads(pickle.dumps(s)).turns[0].id, "t1")

    def test_print_is_a_short_index(self):
        s = asyncio.run(history.read(done(index([summary(n) for n in range(1, 60)]))))
        lines = str(s).splitlines()
        self.assertLessEqual(len(lines), history.LINES)
        self.assertTrue(all(len(line) <= history.WIDTH for line in lines))
        self.assertIn("turns: s.turns", str(s))
        self.assertIn("read_session(turn=N)", lines[-1])
        self.assertIn("12 it  11 b 2 ✗", lines[1])
        self.assertNotIn("x" * 200, str(s))
        one = asyncio.run(history.read(done(index([turn(3, blocks=40)]))))
        self.assertLessEqual(len(str(one).splitlines()), history.LINES + 1)
        self.assertIn("answer 16 chars", str(one))
        self.assertIn("⚠ provider-fallback glm-5.3 → kimi-k2 rate-limit 429", str(one))
        self.assertIn("$ bash-1 → 101", str(one))
        shell = one.turns[0].iterations[0].blocks[0].shells[0]
        self.assertEqual(asyncio.run(shell.output.read()), BODIES["ans"])

    def test_a_summary_turn_points_to_its_blocks(self):
        s = asyncio.run(history.read(done(index([summary(4), summary(5)]))))
        with self.assertRaisesRegex(AttributeError, r"read_session\(turn=4\)"):
            _ = s.turns[0].iterations
        self.assertIn("Blocks: read_session(turn=5)", str(s.turns[1]))
        self.assertEqual(asyncio.run(s.turns[0].error.read()), BODIES["ans"])

    def test_a_large_reply_comes_by_parts(self):
        whole = json.dumps(index([turn(1)]))
        BODIES["reply"] = whole
        reply = {"$reply": {"ref": "reply", "chars": len(whole)}}
        s = asyncio.run(history.read(done(reply)))
        self.assertEqual(s.turns[0].answer.preview, BODIES["ans"])

    def test_search_rows_keep_their_source(self):
        found = {
            "words": ["SUN_LEN"],
            "matched_words": 1,
            "turns_scanned": 7,
            "count": 1,
            "matches": [
                {
                    "turn": 2,
                    "iteration": 1,
                    "block": 3,
                    "part": "stdout",
                    "line": 4,
                    "text": "SUN_LEN",
                    "source": text("out", BODIES["out"]),
                }
            ],
        }
        m = asyncio.run(history.read(done(found)))
        self.assertEqual((m.count, m[0].block), (1, 3))
        self.assertIn("t2i1b3 stdout:4", str(m))
        self.assertTrue(asyncio.run(m[0].source.read()).endswith("END"))

    def test_read_text_has_no_public_name(self):
        tool = {"id": "session.read_text", "params": [], "doc": ""}
        catalog = session_bindings.prepare([tool])
        self.assertIn("session.read_text", catalog.ids)
        self.assertEqual(session_bindings.build(catalog, 1, None, {}), {})


if __name__ == "__main__":
    unittest.main()
