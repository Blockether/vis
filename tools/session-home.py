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


def install_interpreter(work, artifact):
    url = artifact["url"]
    member = artifact["member"]
    if not url.startswith("https://") or not member or Path(member).name != member or member in {".", ".."}:
        raise ValueError("Invalid interpreter archive")
    archive = work / "interpreter.archive"
    sp.run(["curl", "--proto", "=https", "--retry", "3", "-fsSL", url, "-o", archive], check=True)
    if release["sha256"](archive) != artifact["sha256"]:
        raise ValueError("Interpreter archive digest mismatch")
    with (work / member).open("xb") as binary:
        if url.endswith(".zip"):
            with zipfile.ZipFile(archive) as source:
                binary.write(source.read(member))
        else:
            with tarfile.open(archive) as source:
                entry = source.getmember(member)
                if not entry.isfile():
                    raise ValueError("Expected a regular executable")
                binary.write(source.extractfile(entry).read())
    (work / member).chmod(0o755)
    archive.unlink()


def check(work):
    host = sp.check_output(["rustc", "-vV"], text=True)
    target = next(line.split()[1] for line in host.splitlines() if line.startswith("host:"))
    platform = release["TARGET_TAGS"][target]
    tag = platform.replace("darwin-", "macos-")
    release["stage_jail"](target, work)
    packages, _ = release["bundle_runtimes"](target, work)
    failed = []
    for pin in packages:
        package = work / "runtimes" / pin["id"] / pin["version"]
        descriptor = json.loads((package / "vis-runtime.json").read_bytes())
        if "session" not in descriptor["roles"]:
            continue
        if "session" in descriptor.get("platforms", {}).get(platform, {}).get("unavailable", []):
            continue
        binary_dir = work / "bin" / pin["id"]
        tests = package / "vis-tests.json"
        if tests.exists():
            spec = json.loads(tests.read_bytes())
            if "archives" in spec:
                binary_dir.mkdir(parents=True)
                install_interpreter(binary_dir, spec["archives"][tag])
            probe = spec["home"]
        elif descriptor.get("language") == "python":
            probe = 'from pathlib import Path\nprint(Path("~/probe.txt").expanduser().read_text())'
        else:
            raise ValueError(f"Missing home probe for {pin['id']}")
        print(f"Testing {pin['id']} on {tag}", flush=True)
        home = work / "homes" / pin["id"]
        home.mkdir(parents=True)
        env = dict(os.environ, VIS_HOME=str(home), VIS_GATEWAY_RESOURCES=str(work),
                   VIS_TEST_SESSION_PACKAGE=str(package), VIS_TEST_HOME_PROBE=probe)
        env["PATH"] = os.pathsep.join([str(binary_dir), str(Path(sys.executable).parent), env["PATH"]])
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
