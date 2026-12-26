"""The guide of the session package names tools that exist and puts them before the shell."""

import json
import re
import unittest
from pathlib import Path

PACKAGE = Path(__file__).parents[1] / "package" / "session" / "vis-runtime.json"
VERBS = {"build", "check", "format", "run_tests"}


class SessionGuideTest(unittest.TestCase):
    def setUp(self):
        self.prompts = json.loads(PACKAGE.read_text())["session"]["prompts"]

    def test_language_tools_come_before_the_shell(self):
        core = self.prompts["core"]
        languages = core.index("- {{languages}}: check, run_tests and format")
        self.assertLess(core.index("- Files: show("), languages)
        self.assertLess(languages, core.index("- {{shell}}: git"))
        self.assertIn('print(await apropos("regex"))', core)
        self.assertIn('print(await doc("name"))', core)

    def test_the_guide_names_only_verbs_that_exist(self):
        text = " ".join(self.prompts.values())
        named = set(re.findall(r"\b(?:rs|js|py|clj)\.([a-z_]+)", text))
        self.assertLessEqual(named, VERBS)


if __name__ == "__main__":
    unittest.main()
