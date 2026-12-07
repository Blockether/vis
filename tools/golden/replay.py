"""Run each golden set in a fresh gateway and give one pass or fail result."""
import contextlib
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import time

import local_assets
import provider
from harness import ROOT, isolated_home, ready, stop
from stage import staged_packages, staged_runtime
from manual import MANUAL_SETS, staged_manual


# INT8 model scores depend on the CPU kernels of ONNX Runtime. The fixture
# comes from an Apple M4; an Apple M1, Neoverse and x86-64 give other scores
# for the same answer. With VIS_GOLDEN_CPU_SCORES=1 only these paths may differ.
CPU_SCORES = {
    "cover-decision-local": re.compile(
        r'"path":"/body/json/answers/[^/"]+/(confidence|probabilities/[^/"]+|action/act_probability)"'),
}


def cpu_score_diffs(name, lines):
    """True when each diff of the set is a CPU-dependent model score."""
    pattern = CPU_SCORES.get(name)
    diffs = [line for line in lines if line.startswith("diff ")]
    return (os.getenv("VIS_GOLDEN_CPU_SCORES") == "1" and pattern is not None and bool(diffs)
            and all(pattern.search(line) for line in diffs))



def address(child, log, timeout):
    until = time.monotonic() + timeout
    while child.poll() is None and time.monotonic() < until:
        text = log.read_text(errors="replace")
        match = re.search(r"^vis-agent gateway listening on (http://127\.0\.0\.1:(\d+))$", text, re.M)
        if match and 0 < int(match[2]) <= 65535 and int(match[2]) != 7890:
            return match[1], int(match[2])
        time.sleep(0.05)
    raise RuntimeError(f"Gateway did not report a loopback port (exit={child.poll()})")


def needs_manual(name, source):
    """A manual set, or a set that reads a manual page, needs the staged manual."""
    return name in MANUAL_SETS or any(
        exchange["request"]["path"] == "/docs" or exchange["request"]["path"].startswith("/docs/")
        for exchange in source["exchanges"])


def needs_package(source):
    """Session admission, later provider refusals and inventory need a package."""
    if source.get("runtime_packages"):
        return True
    for exchange in source["exchanges"]:
        request = exchange["request"]
        response = exchange.get("response", {})
        if request["method"] == "POST" and request["path"] == "/v1/sessions":
            status = response.get("status", 0)
            if 200 <= status < 300:
                return True
            if status == 503 and response.get("body", {}).get("json", {}).get("error", {}).get("type") == "no-provider":
                return True
        if request["method"] == "GET" and request["path"] == "/v1/runtimes":
            runtimes = response.get("body", {}).get("json", {}).get("runtimes", [])
            if runtimes:
                return True
    return False


def copy_packages(packages, destination):
    """Keep the package tree isolated without copying its data blocks on macOS."""
    if sys.platform == "darwin":
        destination.mkdir()
        subprocess.run(["/bin/cp", "-cRp", f"{packages.resolve(strict=True)}/.", destination],
                       check=True)
    else:
        shutil.copytree(packages, destination, symlinks=True)


def suite(binary, fixtures, timeout=30, strict=False, inference=None):
    rows = []
    clean = True
    resources = staged_runtime()
    packages = staged_packages()
    manual = staged_manual()
    require_runtime = strict and os.getenv("VIS_GOLDEN_REQUIRE_RUNTIME") == "1"
    require_docs = strict and os.getenv("VIS_GOLDEN_REQUIRE_DOCS") == "1"
    require_models = strict and os.getenv("VIS_GOLDEN_REQUIRE_MODELS") == "1"
    # Micro has no inference backend, so model packs do not change its answers.
    absent = micro_absent(ROOT / "tests/golden") if inference is None else set()
    seconds = float(os.getenv("VIS_GOLDEN_SUITE_SECONDS", "180"))
    deadline = time.monotonic() + seconds if strict else None

    def limit():
        if deadline is None:
            return timeout
        left = deadline - time.monotonic()
        if left <= 0:
            raise RuntimeError("required golden replay exceeded its time limit")
        return min(timeout, left)

    for fixture in fixtures:
        limit()
        source = json.loads(fixture.read_text())
        if manual is None and needs_manual(fixture.stem, source):
            rows.append(f"SKIP {fixture.stem}: not staged: run bin/golden stage-docs")
            clean &= not require_docs
            continue
        if needs_package(source) and (resources is None or packages is None):
            rows.append(f"SKIP {fixture.stem}: not staged: run bin/golden stage")
            clean &= not require_runtime
            continue
        profile = source.get("model_assets")
        if fixture.stem in absent and profile != "decision-register":
            profile = None
        models = local_assets.staged_links(profile) if profile else []
        if profile == "decision-training" and not os.getenv("VIS_GOLDEN_TRAINING_PYTHON"):
            rows.append(f"SKIP {fixture.stem}: not staged: set VIS_GOLDEN_TRAINING_PYTHON")
            clean &= inference is not None and not require_models
            continue
        if models is None:
            rows.append(f"SKIP {fixture.stem}: not staged: run bin/golden stage-models {profile}")
            # The register request body is the staged archive, also in micro.
            clean &= (inference is not None or fixture.stem in absent) and not require_models
            continue
        with contextlib.ExitStack() as stack:
            home, token, env = stack.enter_context(isolated_home(separate=True))
            local_assets.link_models(Path(env["VIS_HOME"]), models)
            env.update(local_assets.gateway_env(home, profile))
            if sidecars := os.getenv("VIS_GOLDEN_INFERENCE_DIR"):
                env["VIS_INFERENCE_LIB_DIR"] = str(Path(sidecars).resolve(strict=True))
            if resources:
                env.update(resources)
            if inference is not None:
                env["VIS_INFERENCE_LIB_DIR"] = str(inference)
            if packages and needs_package(source):
                copy_packages(packages, Path(env["VIS_HOME"]) / "runtimes")
            if manual:
                env["VIS_DOCS_DIR"] = str(manual)
            gates, runner_env = stack.enter_context(provider.replay_window(fixture.stem))
            if source.get("provider"):
                provider_port = stack.enter_context(provider.provider(**gates))
                provider.configure(home, provider_port, state=Path(env["VIS_HOME"]), fixture=fixture.stem)
                env["VIS_TEST_PROVIDER_PORT"] = str(provider_port)
            elif fixture.stem in {"errors", "loose-access-settings"} or fixture.stem.startswith("read-fresh-"):
                provider.create_workspace(home, fixture=fixture.stem)
            log = home / "stdout.log"
            command = [binary, "gateway", "start", "--host", "127.0.0.1", "--port", "0",
                       "--token-file", token, "--db", env["VIS_DB_PATH"]]
            if source["require_token"]:
                command.append("--require-token")
            with log.open("wb") as stream:
                child = subprocess.Popen(command, cwd=home / "workspace", env=env,
                                         stdin=subprocess.DEVNULL, stdout=stream, stderr=stream,
                                         start_new_session=True)
                try:
                    url, port = address(child, log, limit())
                    ready(child, token.read_text().strip(), port, timeout=limit())
                    provider.refresh_picker_file(home, fixture.stem)
                    edition = ["--micro"] if inference is None else []
                    result = subprocess.run([ROOT / "target/debug/vis-golden", "replay", url,
                                             *edition,
                                             "--token-file", token, "--shadow-home", home,
                                             fixture.stem], stdout=subprocess.PIPE,
                                            text=True, check=False, timeout=limit(), env={
                                                **(runner_env or os.environ), **local_assets.runner_env(profile),
                                                "VIS_TEST_PROVIDER_PORT": env.get("VIS_TEST_PROVIDER_PORT", ""),
                                            })
                    if result.returncode not in (0, 1):
                        raise RuntimeError(f"replay failed for {fixture.stem}: {result.returncode}")
                finally:
                    stop(child)
        if os.getenv("VIS_GOLDEN_DETAIL") == "1":
            print(result.stdout, file=sys.stderr, end="")
        lines = result.stdout.splitlines()
        match = re.fullmatch(r"summary: (\d+) match, (\d+) absent-backend, (\d+) diff, (\d+) unimplemented",
                             lines[-1]) if lines else None
        if match is None or lines[0] != f"[{fixture.stem}]":
            raise RuntimeError(f"invalid replay output for {fixture.stem}")
        scores = cpu_score_diffs(fixture.stem, lines)
        passed = (int(match[3]) == 0 or scores) and int(match[4]) == 0
        clean &= passed
        exchanges = int(match[1]) + int(match[2]) + int(match[3]) + int(match[4])
        if passed:
            note = " (CPU-dependent scores differ)" if scores else ""
            rows.append(f"PASS {fixture.stem}: {exchanges} exchanges{note}")
        else:
            first = next((line for line in lines if line.startswith(("diff ", "unimplemented "))), "")
            rows.append(f"FAIL {fixture.stem}: {match[3]} diff, {match[4]} unimplemented; {first}")
    if not rows:
        raise RuntimeError("no golden fixtures")
    text = "\n".join(rows)
    if strict and not clean:
        print(text, flush=True)
        sys.exit("golden replay failed")
    return text + "\ngolden replay: " + ("pass" if clean else "fail")


def micro_absent(directory):
    """Sets with exchanges that have a micro edition answer in MICRO."""
    return set(json.loads((directory / "MICRO").read_text()).get("absent_backend", {}))


def full_sets(directory):
    """Sets that need the full edition and the staged inference libraries."""
    names = [name for line in (directory / "FULL").read_text().splitlines()
             if (name := line.strip()) and not name.startswith("#")]
    if not names or len(names) != len(set(names)) or any(
            not re.fullmatch(r"[a-z0-9][a-z0-9-]*", name) for name in names):
        sys.exit("tests/golden/FULL must list distinct golden set names")
    return names


def inference_stage(binary):
    directory = Path(os.getenv("VIS_INFERENCE_LIB_DIR", str(binary.parent / "inference")))
    if not directory.is_dir():
        sys.exit("Full golden replay requires the staged inference libraries")
    return directory.resolve()


def main():
    mode, *args = sys.argv[1:]
    directory = ROOT / "tests/golden"
    full = args[:1] == ["--full"]
    if full:
        args = args[1:]
    if mode != "test" or len(args) > 1:
        sys.exit("usage: bin/golden test [--full] [path-to-gateway]")
    if not directory.exists():
        print("golden replay skipped: tests/golden is absent")
        return
    binary = Path(args[0]).resolve(strict=True) if args else ROOT / "target/debug/vis-micro"
    if full:
        fixtures = [directory / f"{name}.json" for name in full_sets(directory)]
    else:
        fixtures = sorted(directory.glob("*.json"))
    print(suite(binary, fixtures, timeout=30, strict=True,
                inference=inference_stage(binary) if full else None))


if __name__ == "__main__":
    for sig in (signal.SIGTERM, signal.SIGHUP):
        signal.signal(sig, lambda *_: sys.exit(1))
    main()
