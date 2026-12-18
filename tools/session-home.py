"""Check native home expansion through the gateway with each shipped interpreter."""

import json
import os
from pathlib import Path
import runpy
import subprocess as sp
import sys
import tarfile
import tempfile
import zipfile


def install_bb(work, tag, pin):
    name = pin["id"]
    repo = pin["repository"].removeprefix("https://github.com/")
    url = f"https://raw.githubusercontent.com/{repo}/{pin['revision']}/release.lock"
    lines = sp.check_output(["curl", "--retry", "3", "-fsSL", url], text=True).splitlines()
    version = lines[0].split()[0]
    _, suffix, digest = next(row.split() for row in lines if row.startswith(tag + " "))
    url = f"https://github.com/{name}/{name}/releases/download/v{version}/{name}-{version}-{suffix}"
    archive = work / suffix
    sp.run(["curl", "--retry", "3", "-fsSL", url, "-o", archive], check=True)
    if release["sha256"](archive) != digest:
        raise ValueError("bb digest does not match release.lock")
    if suffix.endswith(".zip"):
        with zipfile.ZipFile(archive) as source:
            source.extract("bb.exe", work)
    else:
        with tarfile.open(archive) as source:
            source.extract("bb", work, filter="data")


def check(work):
    host = sp.check_output(["rustc", "-vV"], text=True)
    target = next(line.split()[1] for line in host.splitlines() if line.startswith("host:"))
    tag = release["TARGET_TAGS"][target].replace("darwin-", "macos-")
    release["stage_jail"](target, work)
    packages, _ = release["bundle_runtimes"](target, work)
    failed = []
    for pin in packages:
        package = work / "runtimes" / pin["id"] / pin["version"]
        descriptor = json.loads((package / "vis-runtime.json").read_bytes())
        if descriptor.get("interpreter", {}).get("token") == "bb":
            if tag == "windows-arm64":  # No native bb for this host.
                continue
            install_bb(work, tag, pin)
            probe = """(require '[babashka.fs :as fs])
(println (slurp (str (fs/expand-home "~/probe.txt"))))"""
        else:
            probe = 'from pathlib import Path\nprint(Path("~/probe.txt").expanduser().read_text())'
        print(f"Testing {pin['id']} on {tag}", flush=True)
        home = work / "homes" / pin["id"]
        home.mkdir(parents=True)
        env = dict(os.environ, VIS_HOME=str(home), VIS_GATEWAY_RESOURCES=str(work),
                   VIS_TEST_SESSION_PACKAGE=str(package), VIS_TEST_HOME_PROBE=probe)
        env["PATH"] = os.pathsep.join([str(work), str(Path(sys.executable).parent), env["PATH"]])
        command = (
            "cargo test --locked -j2 -p vis-gateway-server --lib "
            "session_home_matches_native_expansion -- --ignored --nocapture"
        )
        if sp.run(command.split(), env=env).returncode:
            failed.append(pin["id"])
    if failed:
        raise SystemExit(f"Failed home probes: {failed}")


if __name__ == "__main__":
    release = runpy.run_path("tools/release/release")
    with tempfile.TemporaryDirectory() as tmp:
        check(Path(tmp).resolve())
