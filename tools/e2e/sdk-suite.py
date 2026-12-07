"""Run the unchanged real-engine suite from the pinned SDK."""

import argparse
import fcntl
import os
from pathlib import Path
import runpy
import shlex
import shutil
import stat
import subprocess
import sys
import tempfile
import time
from xml.etree import ElementTree

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tools/testenv"))
from sdk_cases import PINNED_SDK_TESTS

SAFE_PATH = "/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
TEMP_ROOT = Path("/tmp")
TEMP_PREFIX = "vis-sdk-suite-"
TEMP_LEASE = ".sdk-suite-lease"
STALE_SECONDS = 2 * 60 * 60
QUICK = (
    "test_real_local_engine or test_local_engine_starts_stdio_command or "
    "test_local_event_polling_uses_the_canonical_cursor_key or "
    "test_threads_sharing_an_engine_each_get_their_own_reply"
)


def interpreter(stage):
    """Find the interpreter in the staged environment."""
    return stage / "env/bin/python"


def sdk_pin():
    """The Python runtime commit in the runtime lock also pins its SDK."""
    for row in (ROOT / "contract/engine/runtimes.lock").read_text().splitlines():
        parts = row.split("#", 1)[0].split()
        if len(parts) == 2 and parts[0].endswith("/vis-python-runtime"):
            return parts[1]
    raise ValueError("The runtime lock has no Python runtime pin.")


def stage_inputs(stage, pin):
    source = Path(subprocess.check_output([ROOT / "bin/sdk-source"], text=True).strip())
    sdk = stage / "sdk"
    shutil.rmtree(sdk, ignore_errors=True)
    shutil.copytree(source, sdk)
    subprocess.run(["uv", "venv", "--python", "3.12", stage / "env"], check=True)
    subprocess.run([
        "uv", "pip", "install", "--python", interpreter(stage), "pytest", sdk,
    ], check=True)
    subprocess.run([ROOT / "bin/stage-runtime-packages", stage / "packages"], check=True)
    release = runpy.run_path(str(ROOT / "bin/release"))
    target = next(line.removeprefix("host: ") for line in
                  subprocess.check_output(["rustc", "-vV"], text=True).splitlines()
                  if line.startswith("host: "))
    resources = stage / "resources"
    resources.mkdir(exist_ok=True)
    release["stage_jail"](target, resources)
    (stage / "sdk-path").write_text(str(sdk.relative_to(stage)) + "\n")
    (stage / "ready").write_text(pin + "\n")


def binaries(quick):
    for name in ("vis-micro", "vis"):
        var = "VIS_SDK_MICRO" if name == "vis-micro" else "VIS_SDK_FULL"
        if configured := os.environ.get(var):
            yield name, Path(configured).resolve(strict=True)
        else:
            if quick:
                raise SystemExit(f"Set {var} to the binary to test.")
            features = ["--features", "full"] if name == "vis" else ["--no-default-features"]
            env = dict(os.environ, VIS_RELEASE_STD="stable", CARGO_TARGET_DIR=str(ROOT / "target"))
            subprocess.run([
                ROOT / "bin/build", "--release", "-p", "vis-gateway", "--bin", name, *features,
            ], cwd=ROOT, env=env, check=True)
            yield name, ROOT / "target/release" / name


def runtime_store(stage):
    """Use the same installed packages for the service check and suite."""
    fixture = os.getenv("VIS_SDK_RUNTIME_STORE")
    store = Path(fixture).resolve(strict=True) if fixture else stage / "packages/runtimes"
    if not any(store.glob("*/*/vis-runtime.json")):
        raise ValueError("Set a runtime store with installed packages for the SDK suite.")
    return store


def clean_stale_suites(parent, checkout, now):
    """Remove old runner homes from this checkout when no suite holds the lease."""
    cutoff = now - STALE_SECONDS
    for root in parent.glob(f"{TEMP_PREFIX}*"):
        try:
            info = root.lstat()
            if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.geteuid() or info.st_mtime >= cutoff:
                continue
            fd = os.open(root / TEMP_LEASE, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
            with os.fdopen(fd) as lease:
                if not stat.S_ISREG(os.fstat(fd).st_mode):
                    continue
                if lease.read(len(str(checkout)) + 2) != f"{checkout}\n":
                    continue
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
                if root.lstat() == info:
                    shutil.rmtree(root)
        except (OSError, UnicodeError):
            # A live run, an old unmarked directory, or a concurrent removal.
            continue


def run_suite(stage, pin, name, binary, quick):
    sdk = stage / (stage / "sdk-path").read_text().strip()
    packages = shlex.quote(str(runtime_store(stage)) + "/.")
    copy_flags = "-cRp" if sys.platform == "darwin" else "-Rp"
    results = stage / "results"
    results.mkdir(exist_ok=True)
    # The fixtures give each engine a new HOME. Install the packages before boot.
    with (
        tempfile.TemporaryDirectory(prefix=TEMP_PREFIX, dir=TEMP_ROOT) as temp,
        (Path(temp) / TEMP_LEASE).open("x") as lease,
    ):
        fcntl.flock(lease, fcntl.LOCK_EX)
        print(ROOT, file=lease, flush=True)
        root = Path(temp)
        launch = root / "launch"
        launch.write_text(
            'set -eu\n'
            'store="$HOME/.vis/runtimes"\n'
            'if [ ! -d "$store" ]; then\n'
            '    mkdir -p "$store"\n'
            f'    cp {copy_flags} {packages} "$store/"\n'
            'fi\n'
            f'exec {shlex.quote(str(binary))} "$@"\n'
        )
        home = root / "home"
        home.mkdir()
        report = results / (f"{name}-quick.xml" if quick else f"{name}.xml")
        test_env = {
            "HOME": str(home), "TMPDIR": str(root), "PATH": SAFE_PATH,
            "PYTHONDONTWRITEBYTECODE": "1", "VIS_GATEWAY_RESOURCES": str(stage / "resources"),
            "VIS_SDK_TEST_INPUTS": str(stage / pin),
            "VIS_TEST_LOCAL_COMMAND": shlex.join(["/bin/sh", str(launch)]),
        }
        options = ["-k", QUICK] if quick else []
        return subprocess.run([
            interpreter(stage), "-m", "pytest", "-q", "-rA", "-p", "no:cacheprovider",
            "--junitxml", report, sdk / "tests/test_engine.py", sdk / "tests/test_local.py",
            *options,
        ], cwd=home, env=test_env, pass_fds=(lease.fileno(),)).returncode


def check_results(report, status, pin):
    expected_failures = {}
    expected_cases = PINNED_SDK_TESTS
    if status != bool(expected_failures):
        print(f"Expected {len(expected_failures)} SDK failures; pytest exited with {status}.", file=sys.stderr)
        return 1
    try:
        cases = ElementTree.parse(report).findall(".//testcase")
    except (OSError, ElementTree.ParseError) as error:
        print(f"Cannot read SDK test results: {error}", file=sys.stderr)
        return 1
    names = {(case.attrib.get("classname"), case.attrib.get("name")) for case in cases}
    files = {"tests.test_engine", "tests.test_local"}
    if (len(cases) != expected_cases or len(names) != expected_cases
            or {file for file, _ in names} != files or any(not name for _, name in names)):
        print(f"Expected {expected_cases} distinct SDK tests.", file=sys.stderr)
        return 1
    matched = set()
    differs = []
    for case in cases:
        name = case.attrib.get("name")
        expected = expected_failures.get(name) if case.attrib["classname"] == "tests.test_engine" else None
        failures = case.findall("failure")
        if case.find("skipped") is not None or case.find("error") is not None:
            differs.append(name)
        elif expected and len(failures) == 1:
            failure = failures[0]
            text = failure.attrib.get("message", "") + "\n" + (failure.text or "")
            if all(part in text for part in expected):
                matched.add(name)
            else:
                differs.append(name)
        elif failures or expected:
            differs.append(name)
    if differs or matched != expected_failures.keys():
        print("SDK results differ from the expected outcomes:", file=sys.stderr)
        for name in sorted(set(differs) | (expected_failures.keys() - matched)):
            print(f"  {name}", file=sys.stderr)
        return 1
    print(f"SDK results: {expected_cases - len(matched)} passes, {len(matched)} known failures, no skips.")
    return 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--stage-only", action="store_true", help="Prepare the pinned test inputs.")
    mode.add_argument("--quick", action="store_true", help="Test the owned engine with staged inputs.")
    mode.add_argument("--require-pass", action="store_true", help="Require each SDK test to pass.")
    args = parser.parse_args()
    clean_stale_suites(TEMP_ROOT, ROOT, time.time())
    pin = sdk_pin()
    stage = ROOT / "target/sdk-suite" / pin
    stamp = stage / "ready"
    if not stamp.is_file() or stamp.read_text().strip() != pin:
        if args.quick:
            parser.error("Run tools/e2e/sdk-suite.sh --stage-only first.")
        stage.mkdir(parents=True, exist_ok=True)
        stage_inputs(stage, pin)
    if args.stage_only:
        return 0
    if args.require_pass:
        subprocess.run([
            sys.executable, ROOT / "tools/e2e/sdk-services.py",
            "--packages", runtime_store(stage),
        ], check=True)
    status = 0
    for name, binary in binaries(args.quick):
        print(f"SDK suite: {name}", flush=True)
        report = stage / "results" / f"{name}.xml"
        if args.require_pass:
            report.unlink(missing_ok=True)
        result = run_suite(stage, pin, name, binary, args.quick)
        if args.require_pass:
            result = check_results(report, result, pin)
        status = result or status
    return status


if __name__ == "__main__":
    sys.exit(main())
