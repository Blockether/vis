import unittest
from io import BytesIO

import numpy as np
import soundfile as sf
from gap_quiet import audit


class Quiet(unittest.TestCase):
    def setUp(self):
        self.pcm = np.full(80000, 0.0001)
        self.rows = [
            [{"start": 0, "end": 48000}, {"start": 48000, "end": 80000}]
            for _ in range(4)
        ]
        for pair in self.rows[:2]:
            for row in pair:
                row["events"] = []
        for pair in self.rows[2:]:
            for row in pair:
                row["words"] = []
        self.rows[1][1]["events"] = [
            [63999, " first"],
            [64000, " word"],
            [70000, "..."],
        ]

    def score(self):
        audio = BytesIO()
        sf.write(audio, self.pcm, 16000, format="WAV", subtype="FLOAT")
        audio.seek(0)
        with sf.SoundFile(audio) as stream:
            return audit(stream, self.rows)

    def test_quiet_noise_across_windows(self):
        stats = self.score()
        self.assertEqual(stats["candidate"], 1)
        self.assertEqual(stats["base"], 0)
        self.rows[0][1]["events"] = [[64000, " one two"]]
        self.assertEqual(self.score()["base"], 1)

    def test_word_in_either_draft_excludes_delivery(self):
        for i in (2, 3):
            with self.subTest(i=i):
                self.rows[i][0]["words"] = [[0, 0, " word"]]
                self.assertEqual(self.score()["candidate"], 0)
                self.rows[i][0]["words"] = []
                self.rows[i][1]["words"] = [[80000, 80000, " word"]]
                self.assertEqual(self.score()["candidate"], 0)
                self.rows[i][1]["words"] = []

    def test_short_loud_block_vetoes_quiet(self):
        self.pcm[:1600] = 0.005
        self.assertEqual(self.score()["candidate"], 0)

    def test_reject_incomplete_or_unpaired_inputs(self):
        self.rows[2][1]["end"] -= 1
        with self.assertRaises(ValueError):
            self.score()
        for pair in self.rows:
            pair.pop()
        with self.assertRaises(ValueError):
            self.score()
