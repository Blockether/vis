from __future__ import annotations

from dataclasses import dataclass

from blockether.vis import Extension


@dataclass(frozen=True)
class TestResult:
    passed: int

    def __str__(self):
        return f"{self.passed} tests passed"


class Py:
    def test_result(self) -> TestResult:
        return TestResult(37)

    def passed_count(self, result: TestResult) -> int:
        return result.passed

    def shout_text(self, text, mark="!"):
        return text.upper() + mark

    def count_words(self, text):
        return len(text.split())


ext = Extension()
ext.expose(Py(), name="py")
