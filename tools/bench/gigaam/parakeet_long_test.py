import unittest
from types import SimpleNamespace

from parakeet_long import timed


class Timing(unittest.TestCase):
    def test_pieces(self):
        r = SimpleNamespace(
            tokens=[" a", "b", "!", " c"],
            timestamps=[0, 0.1, 0.2, 0.3],
            durations=[0.1, 0.1, 0.1, 0],
        )
        self.assertEqual(timed(r, 16), [[16, 4816, " ab!"], [4816, 4816, " c"]])
        r.tokens.append(" c")
        with self.assertRaises(ValueError):
            timed(r, 0)


class Comparison(unittest.TestCase):
    def test_require_both_drafts(self):
        from parakeet_compare import audit

        def row(text):
            return [{"start": 0, "end": 10, "events": [[8, text]]}]

        def draft(text):
            return [{"start": 0, "end": 10, "words": [[1, 2, text]]}]

        rows = [row(""), row("echo"), draft("echo"), draft("echo echo")]
        stats = audit(rows, 10, True)
        self.assertEqual(stats["recovered_shared_word"], 1)
        self.assertEqual(stats["both_improved"], 1)
        self.assertEqual(stats["parakeet_candidate_edits"], 1)
        rows[-1] = draft("")
        self.assertEqual(audit(rows, 10, True)["both_nonempty"], 0)
        with self.assertRaises(ValueError):
            audit(rows, 11, True)

    def test_recordings(self):
        import json
        from pathlib import Path
        from tempfile import TemporaryDirectory

        from parakeet_compare import recordings

        with TemporaryDirectory() as root:
            index = Path(root) / "index"
            for ids in (["../x"], ["a" * 64] * 2):
                index.write_text("\n".join(json.dumps({"id": key}) for key in ids))
                with self.assertRaises(ValueError):
                    list(recordings(index))
