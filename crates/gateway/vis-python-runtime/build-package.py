#!/usr/bin/env python3
"""Build a Vis runtime package.

Usage: build-package.py [--archive] PLATFORM OUTPUT

This file has the build logic for each host. `build-package` runs it on macOS and
Linux. On Windows, run it with a native Python: no POSIX shell is necessary, so an
arm64 host does not run an emulated x64 shell. The build Python supplies its own
bytecode; VIS_CODE_PYTHONS adds interpreters separated by os.pathsep.
"""

import argparse
import os
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent
PLATFORMS = {"macos-arm64", "linux-arm64", "linux-x64", "windows-x64", "windows-arm64"}


class Failure(Exception):
    pass


def special_entry(package):
    for current, dirs, files in os.walk(package):
        for name in dirs + files:
            path = Path(current) / name
            mode = path.lstat().st_mode
            if not (stat.S_ISREG(mode) or stat.S_ISDIR(mode)):
                return path
    return None


# The guest code needs Python 3.12 or newer. An older one gets no cache entry:
# a cache miss compiles from source.
GUEST_PYTHON = (3, 12)


def python_version(python):
    """The (major, minor) version of an interpreter."""
    found = subprocess.run(
        [python, "-I", "-c", "import sys; print(*sys.version_info[:2])"],
        capture_output=True,
        text=True,
        check=True,
    )
    return tuple(int(part) for part in found.stdout.split()[:2])


def ship_guest_code(package):
    """Build cache entries for the packaging Python and any other supplied Pythons."""
    interpreters = [sys.executable]
    interpreters.extend(
        filter(None, os.environ.get("VIS_CODE_PYTHONS", "").split(os.pathsep))
    )
    for python in dict.fromkeys(interpreters):
        version = python_version(python)
        if version < GUEST_PYTHON:
            found = ".".join(map(str, version))
            print(
                f"build-package: no bytecode for {python}: Python {found} is older than 3.12.",
                file=sys.stderr,
            )
            continue
        subprocess.run(
            [python, "-I", "-B", ROOT / "scripts/ship-session-code.py", package],
            check=True,
        )


def build(platform, output, archive):
    if platform not in PLATFORMS:
        raise Failure(f"Unknown platform: {platform}")
    output = Path(output)
    output = output.parent.resolve() / output.name
    if output.exists() or output.is_symlink():
        raise Failure(f"Output already exists: {output}")
    os.umask(0o022)
    scratch = Path(tempfile.mkdtemp(prefix=".vis-package.", dir=output.parent))
    try:
        package = scratch / "package"
        package.mkdir()
        shutil.copyfile(ROOT / "LICENSE", package / "LICENSE")
        subprocess.run(
            [
                sys.executable,
                "-I",
                "-B",
                ROOT / "scripts/stage-session-data.py",
                package,
            ],
            check=True,
        )
        ship_guest_code(package)
        bad = special_entry(package)
        if bad:
            raise Failure(f"The package contains a link or a special file: {bad}")

        if archive:
            built = scratch / "package.tar.gz"
            with tarfile.open(built, "w:gz") as tar:
                tar.add(package, arcname=".")
            os.rename(built, output)
        else:
            os.rename(package, output)
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def main(argv):
    parser = argparse.ArgumentParser(description=(__doc__ or "").partition("\n")[0])
    parser.add_argument("--archive", action="store_true")
    parser.add_argument("platform")
    parser.add_argument("output")
    args = parser.parse_args(argv)
    try:
        build(args.platform, args.output, args.archive)
    except (Failure, subprocess.CalledProcessError, OSError) as error:
        print(f"build-package: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
