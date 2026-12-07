#!/usr/bin/env python3
"""Run the Rust SDK recording comparator against a fresh native gateway."""
import argparse
from contextlib import ExitStack
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
sys.dont_write_bytecode = True
sys.path.insert(0, str(ROOT / "tools/golden"))
from replay import address  # noqa: E402
from manual import staged_manual  # noqa: E402
from harness import isolated_home, ready, stop  # noqa: E402
import provider  # noqa: E402

ORDER_RESULT = re.compile(r"SDK ordered recordings: (\d+) match, (\d+) diff, (\d+) blocked")


def plan_inventory(source, plans):
    """Count distinct references to source captures, not setup requests."""
    if source.is_dir():
        manifest = json.loads((source / "manifest.json").read_text())
        names = [f"{index:04}.part" for index in range(len(manifest["parts"]))]
        if names != manifest["parts"]:
            raise ValueError("Invalid SDK shard names.")
        data = b"".join((source / name).read_bytes() for name in names)
        if len(data) != manifest["size"] or hashlib.sha256(data).hexdigest() != manifest["sha256"]:
            raise ValueError("Invalid SDK shard digest or size.")
    else:
        data = source.read_bytes()
    routes = json.loads(data)["exchanges"]
    captures = {(route, index) for route, cases in routes.items() for index in range(1, len(cases) + 1)}
    seen = set()
    counts = {}
    for plan in plans:
        counts[plan] = 0
        for step in json.loads(plan.read_text())["steps"]:
            if step["kind"] != "exchange":
                continue
            key = step["route"], step["index"]
            if key not in captures or key in seen:
                raise ValueError(f"Missing or duplicate SDK capture in {plan.name}: {key}")
            seen.add(key)
            counts[plan] += 1
    return counts, len(captures) - len(seen)


def plan_result(text, expected):
    """Accept only a complete result for every capture in this plan."""
    lines = text.splitlines()
    match = ORDER_RESULT.fullmatch(lines[-1]) if lines else None
    if match is None or sum(counts := tuple(map(int, match.groups()))) != expected:
        raise ValueError("Incomplete ordered SDK replay result.")
    return counts


def replay(binary, source, order, stage, loopback_provider):
    runner = ROOT / "target/debug/vis-golden"
    with ExitStack() as stack:
        home, token, env = stack.enter_context(isolated_home(separate=True))
        if loopback_provider:
            port = stack.enter_context(provider.provider())
            provider.configure(home, port, state=Path(env["VIS_HOME"]))
        log = home / "gateway.log"
        resources = home
        if stage is not None:
            resources = (stage / "resources").resolve(strict=True)
            runtime_store = stage / "packages/runtimes"
            if not any(runtime_store.glob("*/*/vis-runtime.json")):
                raise ValueError("The SDK stage has no runtime packages")
            flags = "-cRp" if sys.platform == "darwin" else "-Rp"
            subprocess.run(["/bin/cp", flags, runtime_store, Path(env["VIS_HOME"]) / "runtimes"],
                           check=True, env=env)
        env.update(VIS_GATEWAY_RESOURCES=str(resources), ORT_DISABLE_TELEMETRY="1")
        if manual := staged_manual():
            env["VIS_DOCS_DIR"] = str(manual)
        with log.open("wb") as stream:
            child = subprocess.Popen(
                [binary, "gateway", "start", "--host", "127.0.0.1", "--port", "0",
                 "--token-file", token, "--db", env["VIS_DB_PATH"]],
                env=env, cwd=home / "workspace", stdin=subprocess.DEVNULL,
                stdout=stream, stderr=stream, start_new_session=True,
            )
            try:
                url, port = address(child, log, 30)
                ready(child, token.read_text().strip(), port, timeout=30)
                command = [runner, "sdk-report", url, home, str(child.pid), token, source]
                if order is not None:
                    command.append(order)
                result = subprocess.run(command, timeout=240, env={"PATH": os.defpath},
                                        stdout=subprocess.PIPE, text=True)
                print(result.stdout, end="", flush=True)
                result.check_returncode()
                return result.stdout
            finally:
                stop(child)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=ROOT / "target/release/vis-micro")
    parser.add_argument("--recordings", type=Path, help="SDK JSON file or directory of byte shards")
    selection = parser.add_mutually_exclusive_group()
    selection.add_argument("--order", type=Path, action="append", help="Replay one or more plans in fresh gateways.")
    selection.add_argument("--all-orders", action="store_true", help="Replay all tracked plans and count coverage.")
    parser.add_argument("--sdk-stage", type=Path, help="Installed SDK stage for plans that need a session runtime")
    parser.add_argument("--loopback-provider", action="store_true", help="Use the scripted local provider")
    args = parser.parse_args()
    binary = args.binary.resolve(strict=True)
    source = args.recordings
    if source is None:
        source = ROOT / "contract/fixtures/sdk-exchanges.json.parts"
        if not source.is_dir():
            source = ROOT / "contract/fixtures/sdk-exchanges.json"
    source = source.resolve(strict=True)
    plans = (sorted((ROOT / "tests/sdk").glob("ordered-*.json")) if args.all_orders else args.order)
    if not plans:
        replay(binary, source, None, args.sdk_stage, args.loopback_provider)
        return
    plans = [plan.resolve(strict=True) for plan in plans]
    counts, unplanned = plan_inventory(source, plans)
    total = (0, 0, 0)
    for plan in plans:
        print(f"[{plan.stem}]", flush=True)
        result = replay(binary, source, plan, args.sdk_stage, args.loopback_provider)
        total = tuple(a + b for a, b in zip(total, plan_result(result, counts[plan])))
    print(f"SDK plan coverage: {total[0]} match, {total[1]} diff, {total[2]} blocked, {unplanned} unplanned")


if __name__ == "__main__":
    main()
