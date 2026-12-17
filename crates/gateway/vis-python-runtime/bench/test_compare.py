import json
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import compare


class CompareTest(unittest.TestCase):
    def setUp(self):
        self.tmp_path = Path(self.enterContext(tempfile.TemporaryDirectory()))

    def test_nearest_rank(self):
        assert compare.summary([i * 1_000_000 for i in range(100, 0, -1)]) == {
            "p50_ms": 50,
            "p95_ms": 95,
            "p99_ms": 99,
        }

    def test_linux_memory(self):
        tmp_path = self.tmp_path
        (tmp_path / "status").write_text("VmHWM:   512 kB\nVmRSS: 200 kB\n")
        rollup = tmp_path / "smaps_rollup"
        rollup.write_text("Pss: 123 kB\nPss_Anon: 99 kB\nSwapPss: 1 kB\n")
        assert compare.linux_memory(tmp_path) == {"vmhwm_kib": 512, "pss_kib": 123}
        rollup.unlink()
        assert compare.linux_memory(tmp_path) == {"vmhwm_kib": 512}

    def test_sampling_does_not_force_gc_by_default(self):
        tmp_path = self.tmp_path
        descriptor = {"id": "test", "version": "1", "commands": {"session": ["test"]}}
        (tmp_path / "vis-runtime.json").write_text(json.dumps(descriptor))
        with (
            patch.object(compare, "CASES", {"noop": ("pass", "")}),
            patch.object(compare.subprocess, "Popen") as launch,
            patch.object(compare.subprocess, "check_output", return_value=b"12"),
            patch.object(compare, "request", return_value="") as request,
        ):
            peer = launch.return_value.__enter__.return_value
            peer.pid = 99999999
            peer.wait.return_value = 0
            result = compare.measure(tmp_path, 1, 3, 2)
            assert [row["blocks"] for row in result["memory"]] == [0, 2, 3]

            def collections():
                return sum(
                    call.kwargs.get("source", {}).get("text")
                    == "import gc; gc.collect()"
                    for call in request.call_args_list
                )

            assert collections() == 0
            compare.measure(tmp_path, 1, 3, 2, force_gc=True)
            assert collections() == 3
