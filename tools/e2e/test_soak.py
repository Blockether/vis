"""Check the soak counters and failure rules."""

import errno
import os
from pathlib import Path
import struct
import subprocess
import tempfile
import unittest
from unittest.mock import Mock, patch

from soak import check_terminals, extension, launch
import soak_observe as watch


class SoakSample(unittest.TestCase):
    def test_counts_database_sidecars_and_gateway_events(self):
        with tempfile.TemporaryDirectory() as temp:
            state = Path(temp)
            for name, size in (
                ("sessions.sqlite/store.db", 2),
                ("sessions.sqlite/store.db-shm", 5),
                ("gateway/events/test.jsonl", 7),
                ("runtimes/example/events/fixture.json", 11),
                ("sessions.sqlite/store.db.backup", 13),
            ):
                path = state / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(b"x" * size)
            (state / "sessions.sqlite/store.db-wal").write_bytes(
                struct.pack(">8I", 0x377F0682, 3007000, 4096, 3, 5, 0, 0, 0))
            row = watch.sample(os.getpid(), state)
            self.assertEqual(row["store_bytes"], 46)
            self.assertEqual(row["journal_bytes"], 7)
            self.assertEqual(row["wal_header"], {"sequence": 3, "salt": 5, "page_bytes": 4096})
            self.assertGreaterEqual(row["threads"], 1)
            self.assertGreaterEqual(row["tree_rss_bytes"], row["rss_bytes"])

    def test_live_checkpoint_needs_reset_or_generation_change(self):
        def row(seq, count=4096):
            return {"wal_header": {"sequence": seq, "salt": seq + 1} if count else None, "wal_bytes": count}

        self.assertFalse(watch.checkpointed([row(0), row(0, 8192)]))
        self.assertTrue(watch.checkpointed([row(0), row(1)]))
        self.assertTrue(watch.checkpointed([row(0), row(0, 0)]))

    def test_steady_growth_not_one_warmup_jump_fails(self):
        def rows(values):
            return [{"fds": n, "elapsed": 10 * i} for i, n in enumerate(values)]

        steady = watch.trend(rows(range(20, 32)), "fds", 3)
        self.assertTrue(steady["failed"])
        self.assertEqual(steady["per_minute"], 6)
        for values in ([18, 19, 20, 21, 21, 22, 21, 22, 21, 22, 21, 21], [0, 0, 0, 0, 0, 0, 0, 20, 20, 20, 20, 20]):
            self.assertFalse(watch.trend(rows(values), "fds", 3)["failed"])

    def test_lost_and_duplicate_terminal_events_fail(self):
        event = {"type": "turn.completed", "turn_id": "one"}
        expect = {"one": "turn.completed"}
        check_terminals([event], expect)
        with self.assertRaisesRegex(RuntimeError, "do not match"):
            check_terminals([], expect)
        with self.assertRaisesRegex(RuntimeError, "Duplicate terminal"):
            check_terminals([event, event], expect)

    def test_extension_install_reports_the_cli_error(self):
        failure = subprocess.CalledProcessError(2, ["gateway"], stderr="Cannot install the fixture.")
        with tempfile.TemporaryDirectory() as temp, patch("soak.sp.run", side_effect=failure):
            root = Path(temp)
            with self.assertRaisesRegex(RuntimeError, "Cannot install the fixture"):
                extension(Mock(), ["gateway"], {}, root, root, Mock(id="test"), install=True)

    def test_gateway_stops_when_a_process_snapshot_cannot_start(self):
        child = Mock()
        child.poll.return_value = None
        product = Mock(commit="build")
        product.launch.return_value = (["gateway"], {})
        busy = BlockingIOError(errno.EAGAIN, "The host cannot start another process.")
        with tempfile.TemporaryDirectory() as temp, \
                patch("soak.sp.Popen", return_value=child), \
                patch("soak.bench.Gateway") as gateway, \
                patch("soak.bench.harness.stop", side_effect=busy):
            product.resources = Path(temp)
            gateway.return_value.ready.return_value = {"build": "build"}
            with self.assertRaises(BlockingIOError):
                with launch(product, Path(temp), 1, "token", 0, {"startup_ms": []}):
                    raise RuntimeError("The load stopped.")
        child.terminate.assert_called_once()
        child.wait.assert_called_once_with(timeout=12)


if __name__ == "__main__":
    unittest.main()
