import unittest

from gap_pair import shadow


class Shadow(unittest.TestCase):
    def test_primary_wins_and_history_crosses_windows(self):
        def row(start, events):
            return {"start": start, "end": start + 10, "events": events}

        a = [row(0, [[9, "one"]]), row(10, [[20, " two"]])]
        b = [
            row(0, [[5, "other"]]),
            row(10, [[11, " extra"], [15, " one"], [20, " three"]]),
        ]
        result, n, joins = shadow(a, b, 3)
        self.assertEqual(result[0], a[0])
        self.assertEqual(result[1]["events"], [[15, " one"], [20, " two"]])
        self.assertEqual((n, joins), (2, 0))
        with self.assertRaises(ValueError):
            shadow(a, b[:-1])

    def test_guard_waits_for_word_on_both_branches(self):
        def rows(events):
            return [{"start": 0, "end": 50000, "events": events}]

        a = rows([[5280, "one"], [31000, "x"], [40000, "y four"]])
        b = rows([[21000, " two"], [26000, "x three"], [31000, "fold"]])
        result, switches, joins = shadow(a, b, guarded=True)
        self.assertEqual(
            result,
            rows([[5280, "one"], [26000, " three"], [31000, "fold"], [40000, " four"]]),
        )
        self.assertEqual((switches, joins), (2, 0))
