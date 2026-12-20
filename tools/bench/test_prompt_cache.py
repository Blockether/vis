"""Check cache accounting on a small in-memory Vis history."""

from pathlib import Path
import sqlite3
import unittest


class PromptCacheTest(unittest.TestCase):
    def test_reads_writes_and_fold_boundaries(self):
        db = sqlite3.connect(":memory:")
        self.addCleanup(db.close)
        db.row_factory = sqlite3.Row
        db.execute("""
            CREATE TABLE session_turn_iteration (
                session_turn_state_id, position, created_at, llm_actual_provider,
                llm_actual_model, input_tokens, input_cache_read_tokens,
                input_cache_write_tokens, output_tokens, cost_usd,
                prompt_cache_continuity, fold_count
            )
        """)
        db.executemany(
            """INSERT INTO session_turn_iteration VALUES
               (?, ?, ?, NULL, NULL, ?, ?, ?, 0, NULL, NULL, ?)""",
            [
                ("a", 1, 1, 100, 20, 10, 2),
                ("a", 2, 2, 90, 70, 12, 0),
                ("a", 3, 3, None, None, None, 1),
                ("a", 4, 4, 50, 45, 0, 0),
                ("a", 6, 5, 40, 0, 0, 1),
                ("b", 1, 6, 1, 0, 0, 0),
            ],
        )
        query = Path(__file__).with_name("prompt_cache.sql").read_text()
        rows = db.execute(query).fetchall()
        self.assertEqual([r["previous_fold_count"] for r in rows], [None, 2, 1, None, None])
        self.assertEqual([r["prior_input_gap"] for r in rows], [None, 20, None, None, None])
        self.assertEqual(rows[0]["cache_hit_ratio"], 0.2)
        self.assertEqual(rows[0]["regular_input"], 70)
        self.assertEqual(rows[0]["input_without_read"], 80)
        self.assertIsNone(rows[0]["cost_usd"])
