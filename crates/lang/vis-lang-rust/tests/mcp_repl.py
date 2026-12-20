"""Run against a gateway started with --db "$VIS_HOME/probe.db" and vis-agent on PATH."""

import os
import runpy
import sys
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path


def main():
    helper = Path(__file__).resolve().parents[2] / "vis-lang-python/tests/mcp_repl.py"
    mcp = runpy.run_path(str(helper))
    db = Path(os.environ["VIS_HOME"]).resolve() / "probe.db"

    def evaluate(run, code):
        return run(f"print(await lang.repl_eval(language='rust', code={code!r}))").strip().splitlines()[-1]

    def start(run, value):
        code = f"let vis_session_counter = {value}; std::process::id()"
        return int(evaluate(run, code))

    with tempfile.TemporaryDirectory(prefix="rust sessions ") as directory:
        root = Path(directory)
        (root / "Cargo.toml").write_text("[package]\nname='probe'\nversion='0.1.0'\nedition='2024'\n")
        (root / "src").mkdir()
        (root / "src/lib.rs").touch()
        # Run separately with VIS_LANG_IDLE_S=2 on the gateway.
        if sys.argv[1:] == ["--idle"]:
            with mcp["client_at"](root, db) as client:
                run = mcp["session"](client)
                try:
                    # A second MCP round trip can outlast the two-second idle limit.
                    run("""r = await lang.repl_eval(language='rust', code='let vis_session_counter = 101; vis_session_counter')
assert r['is_running'] and r['value'] == '101', r""")
                    time.sleep(5)
                    run("assert not (await lang.repl_status(language='rust'))['is_running']")
                    error = run("print(await lang.repl_eval(language='rust', code='vis_session_counter'))")
                    assert "E0425" in error, error
                finally:
                    run("print(await lang.repl_stop(language='rust'))")
            return
        with mcp["client_at"](root, db) as a, mcp["client_at"](root, db) as b:
            left, right = mcp["session"](a), mcp["session"](b)
            try:
                with ThreadPoolExecutor(2) as pool:
                    preheat = "assert (await lang.repl_start(language='rust', background=True))['state'] == 'warming'"
                    warming = pool.submit(left, preheat)
                    right(preheat)
                    warming.result()
                    left("assert (await lang.repl_start(language='rust'))['state'] == 'ready'")
                    first, second = pool.map(start, [left, right], [101, 202])
                assert first != second
                left("assert (await lang.repl_status(language='rust'))['is_running']")
                assert evaluate(left, "vis_session_counter") == "101"
                assert evaluate(right, "vis_session_counter") == "202"
                left("print(await lang.repl_stop(language='rust'))")
                left("assert (await lang.repl_status(language='rust'))['state'] == 'stopped'")
                assert evaluate(right, "std::process::id()") == str(second)
                assert evaluate(right, "vis_session_counter") == "202"
                error = left("print(await lang.repl_eval(language='rust', code='vis_session_counter'))")
                assert "E0425" in error, error
                assert evaluate(right, "vis_session_counter") == "202"
            finally:
                left("print(await lang.repl_stop(language='rust'))")
                right("print(await lang.repl_stop(language='rust'))")


if __name__ == "__main__":
    main()
