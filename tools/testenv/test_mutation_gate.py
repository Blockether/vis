"""Negative controls for the mutation gate. No compiler or checkout needed."""
from subprocess import CompletedProcess
import unittest

from guard_mutations import classify as classify_guard
from mutation_gate import TARGETS, TEST, classify, gate


class MutationGateTest(unittest.TestCase):
    def setUp(self):
        self.name = next(iter(TARGETS))
        self.results = dict.fromkeys(TARGETS, "killed")
        self.review = {"revision": "current", "decisions": []}

    def check(self):
        gate(TARGETS, self.results, "current", self.review)

    def test_exact_target_set(self):
        self.check()
        del self.results[self.name]
        with self.assertRaises(ValueError):
            self.check()
        self.results["unrelated"] = "killed"
        with self.assertRaises(ValueError):
            self.check()

    def test_blockers_need_action_and_reason_but_neither_waives_a_rerun(self):
        for outcome, action in [("timeout", "rerun"), ("survived", "strengthen-test")]:
            with self.subTest(outcome=outcome):
                self.results[self.name] = outcome
                self.review["decisions"] = []
                with self.assertRaisesRegex(ValueError, "expected " + action):
                    self.check()
                row = {"target": self.name, "disposition": action, "reason": " "}
                self.review["decisions"].append(row)
                with self.assertRaisesRegex(ValueError, "missing reason"):
                    self.check()
                row["reason"] = "replay the boundary case"
                with self.assertRaisesRegex(ValueError, row["reason"]):
                    self.check()

    def test_equivalence_only_for_reviewed_survivor_at_this_revision(self):
        row = {"target": self.name, "disposition": "equivalent", "reviewer": "reviewer",
               "reason": "same predicate enforced twice", "evidence": "case split over both guards"}
        self.review["decisions"] = [row]
        self.results[self.name] = "survived"
        self.check()
        for field in ("reason", "reviewer", "evidence"):
            with self.subTest(field=field):
                saved = row.pop(field)
                with self.assertRaises(ValueError):
                    self.check()
                row[field] = saved
        self.review["revision"] = "older"
        with self.assertRaises(ValueError):
            self.check()
        self.review["revision"] = "current"
        for outcome in ("timeout", "skipped", "build-error", "killed", "equivalent"):
            self.results[self.name] = outcome
            with self.assertRaises(ValueError):
                self.check()
        self.results[self.name] = "survived"
        self.review["decisions"].append(row)
        with self.assertRaises(ValueError):
            self.check()

    def test_guard_needs_one_exact_failure_and_its_assertion(self):
        log = ("test suite::guard ... FAILED\nthread 'suite::guard' panicked at src/lib.rs:1:1:\n"
               "assertion failed: denied\ntest result: FAILED. 0 passed; 1 failed; 0 ignored; 2 filtered out\n")
        result = CompletedProcess([], 101, log, "")
        self.assertEqual(classify_guard(result, "suite::guard", "assertion failed: denied"), "killed")
        mask = "assertion `left == right` failed: mask 0"
        failure = log.replace("assertion failed: denied", mask + "\n  left: true\n right: false")
        self.assertEqual(classify_guard(CompletedProcess([], 101, failure, ""), "suite::guard", mask), "killed")
        for status, text in [(1, log), (101, "build error"), (101, log * 2),
                             (101, log.replace("guard", "other")), (101, log.replace("denied", "unrelated")),
                             (101, log.replace("0 ignored", "1 ignored")),
                             (101, log.replace("assertion failed:", "unrelated panic\nassertion failed:")),
                             (0, "test result: ok. 0 passed; 0 failed; 0 ignored;")]:
            with self.subTest(status=status, text=text), self.assertRaises(ValueError):
                classify_guard(CompletedProcess([], status, text, ""), "suite::guard", "assertion failed: denied")
        with self.assertRaises(ValueError):
            classify_guard(result, "suite::guard", None)
        passed = "test suite::guard ... ok\ntest result: ok. 1 passed; 0 failed; 0 ignored;"
        result = CompletedProcess([], 0, passed, "")
        self.assertEqual(classify_guard(result, "suite::guard", None), "survived")

    def test_only_the_expected_assertion_counts(self):
        assertion = TARGETS[self.name][-1]
        log = (f"test {TEST} ... FAILED\n4 passed; 1 failed; 0 ignored\n"
               f"assertion failed: Profile::for_isolated_worker({assertion}).is_err()")
        result = CompletedProcess([], 101, log, "")
        self.assertEqual(classify(result, assertion), "killed")
        for other in (None, "other"):
            with self.assertRaises(ValueError):
                classify(result, other)
        for status, output in [(1, log), (101, "build error"), (0, "0 passed; 0 failed"),
                               (0, f"test {TEST} ... ok\n4 passed; 0 failed; 1 ignored")]:
            with self.assertRaises(ValueError):
                classify(CompletedProcess([], status, output, ""), assertion)
        passed = CompletedProcess([], 0, f"test {TEST} ... ok\n5 passed; 0 failed; 0 ignored", "")
        self.assertEqual(classify(passed, assertion), "survived")


if __name__ == "__main__":
    unittest.main()
