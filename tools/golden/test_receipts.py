"""Checks for evidence that must not hide missing cases, skips or failures."""

from pathlib import Path
import runpy
import tempfile
import unittest
from xml.etree import ElementTree as ET

RECEIPTS = runpy.run_path(str(Path(__file__).resolve().parents[2] / "bin/receipts"))
REPORT = """| first | 2 | 1 | 0 | 0 | 0 |
| Total | 2 | 1 | 0 | 0 | 0 |
| second | 4 | 0 | 0 | 0 | 0 |
| Total | 4 | 0 | 0 | 0 | 0 |
web on Chromium/1
browser golden: 8 match / 0 diff / 0 unimplemented
"""


def replay(text):
    return RECEIPTS["reports"](text, ["first"], ["second"], ["web"])


class ReceiptTest(unittest.TestCase):
    def test_complete_replays(self):
        rows = replay(REPORT)
        self.assertEqual(rows["vis-micro"]["counts"]["match"], 2)
        self.assertEqual(rows["vis-micro"]["counts"]["absent_backend"], 1)
        self.assertEqual(rows["vis"]["counts"]["match"], 4)
        self.assertEqual(rows["browser"]["sets"]["web"]["browser"], "Chromium/1")

    def test_full_browser_sizes_do_not_mix_replays(self):
        first = "browser boot total (raw, gzip, brotli): 100 50 40 (gzip limit: 55)\n"
        second = "browser boot total (raw, gzip, brotli): 110 55 42 (gzip limit: 60)\n"
        primary, sizes = RECEIPTS["split_browser_report"](first + REPORT + second + REPORT)
        self.assertEqual(primary, first + REPORT)
        self.assertEqual(sizes["vis"]["gzip"], 55)
        self.assertEqual(sizes["vis-micro"]["gzip"], 50)

    def test_micro_browser_size_without_a_limit(self):
        micro = "browser boot total (raw, gzip, brotli): 100 50 40\n"
        full = "browser boot total (raw, gzip, brotli): 110 55 42 (gzip limit: 60)\n"
        primary, sizes = RECEIPTS["split_browser_report"](micro + REPORT + full + REPORT)
        self.assertEqual(primary, micro + REPORT)
        self.assertEqual(sizes["vis-micro"], {"raw": 100, "gzip": 50, "brotli": 40})
        self.assertEqual(sizes["vis"]["gzip_limit"], 60)

    def test_incomplete_or_invalid_replays(self):
        for text, error in (
            (REPORT.replace("| Total | 2", "| Total | 3"), "Invalid native replay total"),
            (REPORT.replace("first", "unknown"), "Missing or extra replay sets"),
            (REPORT.replace("| first |", "| first | 0 | 0 | 0 | 0 | 0 |\n| first |"), "Duplicate native"),
            (REPORT.replace("4 | 0 | 0 | 0 | 0", "3 | 0 | 0 | 0 | 1"), "Differences or skips"),
            (REPORT.replace("4 | 0 | 0 | 0 | 0", "3 | 0 | 1 | 0 | 0"), "Differences or skips"),
            (REPORT.replace("| 2 | 1 |", "| 0 | 0 |").replace("| Total | 0 | 0 |", "| Total | 0 | 0 |"),
             "Empty replay set"),
            (REPORT.replace("8 match", "0 match"), "Empty replay set"),
            (REPORT.replace("8 match / 0 diff", "7 match / 1 diff"), "Differences or skips"),
            (REPORT + "web on" + REPORT.split("web on")[1], "Duplicate browser"),
            (REPORT.split("web on")[0], "Missing or extra replay sets"),
        ):
            with self.subTest(error=error), self.assertRaisesRegex(ValueError, error):
                replay(text)

    def test_sdk_report_counts_and_rejects_missing_or_duplicate_cases(self):
        suite = ET.Element("testsuite")
        for index in range(65):
            case = ET.SubElement(suite, "testcase", {
                "classname": "tests.test_engine" if index < 30 else "tests.test_local",
                "name": f"test_{index}",
            })
        ET.SubElement(case, "failure")
        ET.SubElement(suite[-2], "skipped")
        with tempfile.TemporaryDirectory() as temp:
            report = Path(temp) / "report.xml"
            ET.ElementTree(suite).write(report)
            result = RECEIPTS["sdk_results"](report)
            self.assertEqual(result["counts"], {"pass": 63, "error": 0, "failure": 1, "skipped": 1})
            self.assertEqual(result["tests"]["tests.test_local::test_64"], "failure")
            suite.remove(case)
            ET.ElementTree(suite).write(report)
            with self.assertRaisesRegex(ValueError, "all 65 tests"):
                RECEIPTS["sdk_results"](report)
            suite.append(suite[0])
            ET.ElementTree(suite).write(report)
            with self.assertRaisesRegex(ValueError, "Duplicate SDK result"):
                RECEIPTS["sdk_results"](report)
