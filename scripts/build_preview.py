"""Estimate selected Cargo output in bytes. Run python3 scripts/build_preview.py.

This is not a deletion plan. No lock excludes builders or new starts. A scan
can race with writes; snapshots, clones and open files can retain blocks.
"""

import argparse
import json
import os
import re
import stat
import time
import tomllib
from contextlib import ExitStack, contextmanager
from pathlib import Path

SIGNATURE = b"Signature: 8a477f597d28d172789f06886806bc55"
SERVER = "vis-gateway-server"


def require(ok, reason):
    if not ok:
        raise OSError(reason)


def stamp(info):
    return info.st_dev, info.st_ino, info.st_ctime_ns, info.st_mtime_ns


@contextmanager
def opened(parent, name, directory=True, *, ancestor=False):
    flags = os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK
    if directory:
        flags |= os.O_DIRECTORY
    fd = os.open(name, flags, dir_fd=parent)
    try:
        before = os.fstat(fd)
        if parent is not None and not ancestor:
            require(before.st_dev == os.fstat(parent).st_dev, "unexpected volume")
        if not directory:
            require(stat.S_ISREG(before.st_mode), "not a regular file")
        yield fd
        after = os.stat(name, dir_fd=parent, follow_symlinks=False)
        stable = (
            os.path.samestat(before, after)
            if ancestor
            else stamp(before) == stamp(after)
        )
        require(stable, f"changed during scan: {name}")
    finally:
        os.close(fd)


def manifest(parent):
    with opened(parent, "Cargo.toml", False) as fd:
        with os.fdopen(fd, "rb", closefd=False) as source:
            return tomllib.load(source)


def workspace(root):
    try:
        members = manifest(root).get("workspace", {}).get("members", [])
        require(
            isinstance(members, list) and "crates/gateway/*" in members,
            "not the Vis workspace",
        )
        with opened(root, "crates") as crates, opened(crates, "gateway") as gateway:
            with opened(gateway, SERVER) as package:
                require(
                    manifest(package).get("package", {}).get("name") == SERVER,
                    "wrong gateway package",
                )
    except (ValueError, AttributeError, TypeError) as error:
        raise OSError("invalid workspace manifest") from error


def preview(root, timeout=30):
    deadline = time.monotonic() + timeout
    require(
        root.anchor == "/" and ".." not in root.parts and len(root.parts) > 1,
        "ambiguous workspace path",
    )
    totals = {
        "incremental_only": 0,
        "objects_only": 0,
        "shared": 0,
        "external_links": 0,
    }
    linked = {}

    def entries(fd):
        with os.scandir(fd) as rows:
            for row in rows:
                if time.monotonic() >= deadline:
                    raise TimeoutError("scan timed out")
                info = row.stat(follow_symlinks=False)
                require(
                    stat.S_ISREG(info.st_mode) or stat.S_ISDIR(info.st_mode),
                    "unexpected link or special file",
                )
                require(info.st_dev == device, "unexpected volume")
                yield row.name, info

    def count(info, group):
        if info.st_mode & 0o111:
            return
        size = info.st_blocks * 512
        if info.st_nlink == 1:
            totals[group] += size
            return
        # All files are on one device. Charge each inode only on its last link.
        previous, seen, first = linked.get(info.st_ino, (info, 0, group))
        require(stamp(previous) == stamp(info) and seen < info.st_nlink, "link changed")
        linked[info.st_ino] = (info, seen + 1, first if first == group else "shared")

    def cache(fd, depth=0):
        require(depth <= 64, "unexpected cache depth")
        for name, info in entries(fd):
            if stat.S_ISDIR(info.st_mode):
                with opened(fd, name) as child:
                    require(os.path.samestat(info, os.fstat(child)), "cache changed")
                    cache(child, depth + 1)
            elif name.endswith((".o", ".bin")):
                count(info, "incremental_only")

    with ExitStack() as stack:

        def directory(parent, name):
            return stack.enter_context(opened(parent, name))

        parent = None
        for part in root.parts[:-1]:
            parent = stack.enter_context(opened(parent, part, ancestor=True))
        base = stack.enter_context(opened(parent, root.name, ancestor=True))
        workspace(base)
        target = directory(base, "target")
        marker = stack.enter_context(opened(target, "CACHEDIR.TAG", False))
        require(
            os.read(marker, len(SIGNATURE) + 1) == SIGNATURE + b"\n",
            "invalid Cargo cache marker",
        )
        debug = directory(target, "debug")
        device = os.fstat(debug).st_dev
        cache(directory(debug, "incremental"))
        server = directory(directory(debug, "build"), SERVER)
        for key, info in entries(server):
            require(
                re.fullmatch(r"[a-f0-9]{16}", key) and stat.S_ISDIR(info.st_mode),
                "unexpected Cargo layout",
            )
            with opened(server, key) as unit, opened(unit, "out") as out:
                require(os.path.samestat(info, os.fstat(unit)), "unit changed")
                for name, item in entries(out):
                    if stat.S_ISREG(item.st_mode) and name.endswith(".rcgu.o"):
                        count(item, "objects_only")
    for info, seen, group in linked.values():
        totals[group if seen == info.st_nlink else "external_links"] += (
            info.st_blocks * 512
        )
    totals["combined"] = (
        totals["incremental_only"] + totals["objects_only"] + totals["shared"]
    )
    return {
        "allowed": False,
        "reason": "Concurrent builds and new starts are not excluded. Owner approval required.",
        "target": str(root / "target"),
        "estimate": "Allocated bytes, non-executable files only. Not a snapshot or guaranteed free space.",
        "scope": [
            "debug/incremental/**/*.{bin,o}",
            "debug/build/vis-gateway-server/<hash>/out/*.rcgu.o",
        ],
        **totals,
    }


if __name__ == "__main__":
    argparse.ArgumentParser(description=__doc__).parse_args()
    try:
        report = preview(Path(__file__).absolute().parents[1])
    except OSError as error:
        raise SystemExit(f"Preview unavailable; cleanup refused: {error}") from error
    print(json.dumps(report, indent=2))
