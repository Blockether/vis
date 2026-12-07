"""Prepare the locked runtime packages and native jail for local golden replay."""
import argparse
import hashlib
import os
from pathlib import Path
import platform
import runpy
import subprocess
import tarfile
import tempfile


ROOT = Path(__file__).resolve().parents[2]
RELEASE = runpy.run_path(str(ROOT / "bin/release"))
# The runtime package set of the recordings. Releases can ship a later set.
GOLDEN_LOCK = ROOT / "tests/golden/runtimes.lock"


def host_target():
    arch = {"arm64": "aarch64", "aarch64": "aarch64", "x86_64": "x86_64"}.get(platform.machine())
    os_tag = {"Darwin": "apple-darwin", "Linux": "unknown-linux-gnu"}.get(platform.system())
    if arch and os_tag:
        return f"{arch}-{os_tag}"
    return None


def resource_stage(target):
    return ROOT / "target/golden-runtime" / RELEASE["JAIL_TAG"] / target


def staged_runtime():
    """Return the resources for a staged package, without looking in the user's home."""
    target = host_target()
    if target is None:
        return None
    resources = resource_stage(target)
    files = RELEASE["jail_files"](RELEASE["TARGETS"][target][0])
    tag = RELEASE["TARGETS"][target][0]
    jail = resources / "vis-jail/prebuilds" / tag
    if (all((jail / name).is_file() for name in files)
            and (jail / "release.json").is_file()
            and (resources / "tokenizer" / RELEASE["TOKENIZER_NAME"]).is_file()):
        return {"VIS_GATEWAY_RESOURCES": str(resources)}
    return None


def package_stage():
    """Use a separate stage for each runtime pin and host target."""
    target = host_target()
    if target is None:
        return None
    pins = tuple(RELEASE["runtime_pins"](GOLDEN_LOCK))
    if not pins:
        raise ValueError("Set at least one package in the runtime lock.")
    key = hashlib.sha256(repr(pins).encode()).hexdigest()
    return ROOT / "target/golden-packages" / target / key


def staged_packages():
    if fixture := os.getenv("VIS_GOLDEN_RUNTIME_STORE"):
        store = Path(fixture).resolve(strict=True)
        if not any(store.glob("*/*/vis-runtime.json")):
            raise ValueError("The replay fixture store must contain an installed package.")
        return store
    directory = package_stage()
    if (directory is not None and (directory / "ready").is_file()
            and any((directory / "runtimes").glob("*/*/vis-runtime.json"))):
        return directory / "runtimes"
    return None


def stage_packages():
    destination = package_stage()
    if destination is None:
        raise ValueError("The replay package requires macOS or Linux on arm64 or x86-64.")
    if (destination / "ready").is_file():
        return destination
    destination.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="stage-", dir=destination.parent) as temp:
        home = Path(temp) / "home"
        subprocess.run([ROOT / "bin/stage-runtime-packages", "--lock", GOLDEN_LOCK, home], check=True)
        (home / "ready").touch()
        home.rename(destination)
    return destination


def stage_resources(cache):
    target = host_target()
    if target is None:
        raise ValueError("The replay resources require macOS or Linux on arm64 or x86-64.")
    destination = resource_stage(target)
    if staged_runtime():
        return destination
    if destination.exists():
        raise ValueError(f"Incomplete stage. Remove {destination} before staging again.")
    destination.parent.mkdir(parents=True, exist_ok=True)
    tag = RELEASE["TARGETS"][target][0]
    os.environ["VIS_RELEASE_CACHE"] = str(cache)
    with tempfile.TemporaryDirectory(prefix="stage-", dir=destination.parent) as temp:
        resources = Path(temp) / "resources"
        resources.mkdir()
        RELEASE["stage_jail"](target, resources)
        (resources / f"vis-jail-{tag}.tar.gz").unlink(missing_ok=True)
        RELEASE["stage_tokenizer"](resources)
        resources.rename(destination)
    return destination


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--cache", type=Path, default=ROOT / "target/golden-cache",
                        help="directory of pinned archives to reuse before downloading")
    parser.add_argument("--packages-only", action="store_true", help="stage only the locked packages")
    parser.add_argument("--resources-only", action="store_true", help="stage only the jail and vocabulary")
    parser.add_argument("--paths", action="store_true", help="print the complete local stage without downloads")
    args = parser.parse_args()
    if args.paths:
        packages = staged_packages()
        worker = staged_runtime()
        if packages and worker:
            print(packages.parent)
            print(worker["VIS_GATEWAY_RESOURCES"])
        return
    try:
        if not args.packages_only:
            print(stage_resources(args.cache.resolve()))
        if not args.resources_only:
            print(stage_packages())
    except (OSError, ValueError, tarfile.TarError, subprocess.CalledProcessError) as error:
        parser.exit(1, f"golden stage: {error}\n")


if __name__ == "__main__":
    main()
