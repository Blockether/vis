"""Check path matching and the OpenAPI coverage gate."""
import hashlib
from pathlib import Path
import tempfile
import unittest

from coverage_inventory import Inventory, render, verified_capture


def inventory():
    paths = {"/docs/{path}": "docs", "/docs/start": "start", "/v1/sessions/{sid}": "session",
             "/v1/sessions/current": "current"}
    return Inventory({"paths": {path: {"get": {"operationId": name}, "parameters": []}
                                for path, name in paths.items()}})


class CoverageTest(unittest.TestCase):
    def test_inherited_capture_requires_exact_pin_source_and_bytes(self):
        raw = b'{"engine":{"commit":"recorded"}}'
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "set.json"
            path.write_bytes(raw)
            rule = {"pin": "pinned", "recorded_at": "recorded",
                    "sha256": {path.name: hashlib.sha256(raw).hexdigest()}}
            self.assertEqual("recorded", verified_capture(path, "pinned", rule)["engine"]["commit"])
            self.assertEqual("recorded", verified_capture(path, "recorded", {})["engine"]["commit"])
            for pin, manifest in (("another", rule), ("pinned", {**rule, "recorded_at": "wrong"}),
                                  ("pinned", {**rule, "sha256": {}})):
                with self.assertRaisesRegex(ValueError, "does not name the recording pin"):
                    verified_capture(path, pin, manifest)
            path.write_bytes(raw + b" ")
            with self.assertRaisesRegex(ValueError, "does not name the recording pin"):
                verified_capture(path, "pinned", rule)

    def test_literal_path_and_docs_catch_all(self):
        data = inventory()
        self.assertEqual("current", data.match("GET", "/v1/sessions/current?limit=1").id)
        self.assertEqual("session", data.match("GET", "/v1/sessions/<uuid-1>").id)
        self.assertEqual("start", data.match("GET", "/docs/start").id)
        self.assertEqual("docs", data.match("GET", "/docs/assets/search.json").id)
        self.assertIsNone(data.match("POST", "/docs/start"))
        self.assertIsNone(data.match("GET", "/v1/sessions/one/two"))

    def test_gate_requires_reason_and_removes_it_after_pair(self):
        data = inventory()
        exceptions = {"docs": "Needs a doc page.", "start": "Needs a local manual.",
                      "current": "Needs a current session.", "session": "Needs a new session."}
        with self.assertRaisesRegex(ValueError, "add recordings or reasons"):
            data.validate({})
        data.validate(exceptions)
        self.assertIn("| `docs` | GET | `/docs/{path}` | No request | Needs a doc page. |",
                      render(data, exceptions))
        for status in (200, 403):
            data.record("sessions", {"request": {"method": "GET", "path": "/v1/sessions/${sid}"},
                                     "sent": {"method": "GET", "path": "/v1/sessions/<uuid-1>"},
                                     "response": {"status": status}})
        with self.assertRaisesRegex(ValueError, "remove exception for session"):
            data.validate(exceptions)
        del exceptions["session"]
        data.validate(exceptions)
        self.assertIn("| `session` | GET | `/v1/sessions/{sid}` | Success and refusal | — |",
                      render(data, exceptions))


if __name__ == "__main__":
    unittest.main()
