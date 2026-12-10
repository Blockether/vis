from __future__ import annotations

from dataclasses import dataclass

from blockether.vis import Extension


@dataclass(frozen=True)
class TestResult:
    passed: int

    def __str__(self):
        return f"{self.passed} tests passed"


class Py:
    async def test_result(self) -> TestResult:
        return TestResult(37)

    async def passed_count(self, result: TestResult) -> int:
        return result.passed

    async def shout_text(self, text, mark="!"):
        return text.upper() + mark

    async def count_words(self, text):
        return len(text.split())


ext = Extension()
ext.expose(Py(), name="py")
