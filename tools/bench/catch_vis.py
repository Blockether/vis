r"""Prepare official CATCH requests through the Vis test gateway, without an LLM.

Install .[parquet] from https://github.com/Deeeeex/CATCH-Bench at
febc9e88d9e9802281ef59cfd57cc4998298ac20.
Use DexterChan/CATCH data at 75e8f7587c9b0ef8ca3c5da7c2f6f254124b475b.
From the workspace root, with SPLIT=source_native or fresh:

    python tools/bench/catch_vis.py "$DATA/data/trajectories/$SPLIT.parquet" \
        "$DATA/data/probes/$SPLIT.parquet" "$RUN/$SPLIT"

Use the resulting requests.jsonl with the upstream answer and score commands.
The policy is a deterministic first-event plus recent-suffix baseline. The gateway
folds a single imported log, not an interactive session with autonomous triggers.
"""

import argparse
import json
import os
import subprocess
import tempfile
from pathlib import Path

from catch_bench import baselines, run
from catch_bench.io import keyed, write_rows


def gateway_test():
    build = subprocess.run(
        ["cargo", "test", "--locked", "-p", "vis-gateway-server", "--lib",
         "--no-run", "--message-format=json"],
        check=True, stdout=subprocess.PIPE, text=True,
    )
    executables = [
        item["executable"] for item in map(json.loads, build.stdout.splitlines())
        if item.get("executable") and item["target"]["name"] == "vis_gateway_server"
    ]
    binary, = executables
    return binary


def commit(trajectory):
    """The upstream pre-probe interface exposes no key, probe or gold."""
    events = trajectory["events"]
    first = baselines.render_events(events[:1])
    # Reserve space for the gateway's memory header and separators.
    remaining = baselines.ACTIVE_CONTEXT_BUDGET - baselines.count_tokens(first) - 64
    if remaining <= 0:
        raise ValueError("First event exceeds the artifact budget")
    suffix = baselines.suffix_within_budget(events[1:], remaining)
    gist = baselines.render_events([events[0], *suffix]).strip()
    with tempfile.TemporaryDirectory() as work:
        case = Path(work)
        (case / "events").write_text(baselines.render_events(events), encoding="utf-8")
        (case / "gist").write_text(gist, encoding="utf-8")
        subprocess.run(
            [os.environ["VIS_CATCH_TEST"], "--ignored", "catch_pre_probe"],
            env={**os.environ, "VIS_CATCH_CASE": work},
            check=True, capture_output=True, timeout=60,
        )
        return (case / "memory").read_text(encoding="utf-8")


def checked(rows):
    for row in rows:
        if row["status"] != "ok":
            raise ValueError(f"CATCH stage failed: {row}")
        yield row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("trajectories", type=Path)
    parser.add_argument("probes", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    os.environ["VIS_CATCH_TEST"] = gateway_test()
    args.output.mkdir(parents=True, exist_ok=False)
    commits = args.output / "commits.jsonl"
    requests = args.output / "requests.jsonl"
    policy = f"{Path(__file__).resolve()}:commit"
    write_rows(commits, checked(run.commit(args.trajectories, policy, track="pre")))
    write_rows(requests, checked(run.requests(commits, args.probes)))
    sizes = [row["artifact_tokens"] for _, row in keyed(requests)]
    if not sizes or max(sizes) > baselines.ACTIVE_CONTEXT_BUDGET:
        raise ValueError("Missing or oversized artifacts")
    print(json.dumps({"prepared": len(sizes), "max_tokens": max(sizes)}))


if __name__ == "__main__":
    main()
