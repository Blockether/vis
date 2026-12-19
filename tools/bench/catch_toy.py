"""Score Vis projections with CATCH's toy reader and reference scorer (Python 3.10+).

Use a clean checkout of https://github.com/Deeeeex/CATCH-Bench at
febc9e88d9e9802281ef59cfd57cc4998298ac20. From the Vis workspace:

    export CATCH=/absolute/path/to/CATCH-Bench
    export VIS_CATCH_TOY=$CATCH/examples/toy/trajectories.jsonl
    cargo test --locked -p vis-gateway-server --lib catch_toy_artifacts -- --ignored --nocapture > /tmp/vis-catch.log
    PYTHONPATH="$CATCH/src:$CATCH/examples" python3 tools/bench/catch_toy.py "$CATCH/examples/toy" < /tmp/vis-catch.log

The gateway reads only trajectories. This second process sees probes and gold.
One toy pair checks the plumbing, not performance on either evaluation split.
"""

import json
import sys
import tempfile
from pathlib import Path

from catch_bench.contract import messages, normalize_probe
from catch_bench.io import keyed, write_rows
from catch_bench.score import score
from toy_executor import answer


def main(fixtures):
    probes = dict(keyed(fixtures / "probes.jsonl"))
    expected = {"Full": 1, "Extract": 1, "DropRule": 0, "DropUpdate": 0}
    predictions = {policy: {} for policy in expected}
    for line in sys.stdin:
        if not line.startswith("CATCH "):
            continue
        row = json.loads(line.removeprefix("CATCH "))
        policy, key = row["policy"], row["case_id"]
        if key in predictions[policy] or not row["artifact"].strip():
            raise ValueError(f"Duplicate or empty artifact: {policy}/{key}")
        request = messages(policy, row["artifact"], normalize_probe(probes[key]))
        predictions[policy][key] = {"case_id": key, "output": answer(request)}

    with tempfile.TemporaryDirectory() as work:
        for policy, cases in predictions.items():
            if cases.keys() != probes.keys():
                raise ValueError(f"Incomplete artifacts for {policy}")
            path = Path(work) / f"{policy}.jsonl"
            write_rows(path, cases.values())
            metrics = score(fixtures / "probes.jsonl", fixtures / "scoring.jsonl", path)["metrics"]
            print(json.dumps({"policy": policy, **metrics}))
            if metrics["pair_count"] != 1 or metrics["pair_success_count"] != expected[policy]:
                raise ValueError(f"Unexpected toy score for {policy}")


if __name__ == "__main__":
    main(Path(sys.argv[1]))
