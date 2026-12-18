"""Run after tools/test-env stage and cargo build -p vis-gateway-server.

Each JSON line measures a fresh CLI session on a fresh, ready gateway. Both
clocks start before CLI spawn. The loopback provider observes the first model
request and the return of the first py3 result, not the final answer or SSE.
Gateway startup, staging and shutdown are outside the measured interval.
"""

import argparse
import json
from pathlib import Path
import shutil
from time import perf_counter_ns

from harness import isolated_home
from provider import MODEL, configure, provider
from stage import staged_packages, staged_runtime
from test_gateways import Gateway


class Probe:
    def __init__(self, engine):
        self.engine = engine
        self.request = None
        self.result = None
        self.content = None

    def start(self):
        self.started = perf_counter_ns()

    def __call__(self, body):
        now = perf_counter_ns()
        if self.request is None:
            self.request = now
            code = 'import sys; print(sys.implementation.name + ":" + str(6 * 7))'
            call = {"index": 0, "id": "cold-probe", "type": "function",
                    "function": {"name": "py3", "arguments": json.dumps({"code": code})}}
            return {"tool_calls": [call]}, "tool_calls"
        if self.result is None:
            self.result = now
            tail = body["messages"][-1]
            if tail.get("role") == "tool" and tail.get("tool_call_id") == "cold-probe":
                self.content = tail.get("content")
        return {"content": "Done."}, "stop"

    def timings(self):
        if f"{self.engine}:42" not in str(self.content):
            raise RuntimeError(f"Expected {self.engine}:42 in first tool result: {self.content!r}")
        return {"first_request_ms": (self.request - self.started) / 1e6,
                "first_result_ms": (self.result - self.started) / 1e6}


def sample(engine, packages, worker):
    probe = Probe(engine)
    runtime = "python" if engine == "cpython" else engine
    with isolated_home(separate=True) as (home, _, env), provider(chat=probe) as port:
        env.update(worker, VIS_LOGIN_ENV="0", VIS_TEST_PROVIDER_PORT=str(port))
        state = Path(env["VIS_HOME"])
        shutil.copytree(packages, state / "runtimes")
        configure(home, port, state=state)
        client = Gateway(home, env)
        try:
            client.start()
            probe.start()
            result = client.cli("--runtime", runtime, "-p", "--json", "--persist",
                                "--provider", "script", "--model", MODEL, "Cold probe.",
                                remote=client, check=False)
            if result.returncode:
                raise RuntimeError(f"{engine}: {result.stderr or result.stdout}")
            return {"engine": engine, "session_id": json.loads(result.stdout)["session_id"],
                    **probe.timings()}
        finally:
            client.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=5, help="samples per engine")
    args = parser.parse_args()
    if args.runs < 1:
        parser.error("--runs must be positive")
    packages, worker = staged_packages(), staged_runtime()
    if packages is None or worker is None:
        parser.error("Run tools/test-env stage first")
    engines = ["cpython", "micropython"]
    for _ in range(args.runs):
        for engine in engines:
            print(json.dumps(sample(engine, packages, worker)), flush=True)
        engines.reverse()


if __name__ == "__main__":
    main()
