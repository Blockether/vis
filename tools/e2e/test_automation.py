"""Check the automation probe's topic stream without a gateway."""

from io import BytesIO
from pathlib import Path
import runpy
from tempfile import TemporaryDirectory
from types import SimpleNamespace
import unittest
from unittest.mock import patch
from urllib.parse import parse_qs, urlsplit


AUTOMATION = runpy.run_path(str(Path(__file__).with_name("automation.py")))


class TopicStream(unittest.TestCase):
    def test_reads_the_completed_signal_from_the_ready_stream(self):
        stream = BytesIO(
            b': ready\n\n: keep-alive\n\n'
            b'event: signal\ndata: {"topic":"vis.automation.changed"}\n\n'
            b'event: signal\ndata: {"topic":"vis.automation.run.completed","scope":"global",'
            b'"data":{"run_id":"run"}}\n\n'
        )
        stream.status = 200
        stream.headers = {"Content-Type": "text/event-stream"}
        with TemporaryDirectory() as temp, patch("urllib.request.build_opener") as opener:
            host = SimpleNamespace(home=Path(temp), url="http://127.0.0.1:8000")
            (host.home / "gateway.token").write_text("fixture-token")
            opener.return_value.open.return_value = stream
            with AUTOMATION["automation_signals"](host, "test-lease") as response:
                signal = AUTOMATION["completed_signal"](response)
            self.assertTrue(stream.closed)
            self.assertEqual((signal["scope"], signal["data"]["run_id"]), ("global", "run"))
            request = opener.return_value.open.call_args.args[0]
            url = urlsplit(request.full_url)
            self.assertEqual(url.path, "/v1/events")
            self.assertEqual(parse_qs(url.query), {"topic": ["vis.automation.#"], "scope": ["global"]})
            self.assertFalse(url.fragment)
            self.assertEqual(request.get_method(), "GET")
            self.assertEqual(request.get_header("Accept"), "text/event-stream")
            self.assertEqual(request.get_header("X-vis-client-id"), "test-lease")
            self.assertEqual(request.get_header("X-vis-protocol"), "25")
