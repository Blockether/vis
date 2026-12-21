"""Estimate selected Cargo output in bytes. Run python3 scripts/build_preview.py.

The default takes no locks. --manifest briefly holds advisory Cargo locks. A scan
can race with writes; snapshots, clones and open files can retain blocks.
"""

import argparse
import hashlib
import json
import os
import re
import stat
import time
import tomllib
from contextlib import ExitStack, contextmanager
from pathlib import Path

from build_policy import eligible, require

SIGNATURE = b"Signature: 8a477f597d28d172789f06886806bc55"
SERVER = "vis-gateway-server"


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


@contextmanager
def profile(root):
    require(
        root.anchor == "/" and ".." not in root.parts and len(root.parts) > 1,
        "ambiguous workspace path",
    )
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
        yield debug
        workspace(base)


LOCKS = (".cargo-build-lock", ".cargo-lock", ".cargo-artifact-lock")


@contextmanager
def cargo_locks(parent):
    """Block cooperative debug builds only, without creating or waiting on locks."""
    import fcntl

    with ExitStack() as stack:
        held = {}
        for name in LOCKS:
            fd = stack.enter_context(opened(parent, name, False))
            info = os.fstat(fd)
            require(info.st_nlink == 1 and not info.st_size, "ambiguous lock")
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            held[name] = info

        def verify():
            for name, info in held.items():
                now = os.stat(name, dir_fd=parent, follow_symlinks=False)
                require(
                    stamp(info) == stamp(now) and now.st_nlink == 1, "replaced lock"
                )

            return LOCKS[-1], fd

        verify()
        yield verify
        verify()


def identity(info):
    return (*stamp(info), info.st_mode, info.st_size, info.st_blocks, info.st_nlink)


def inventory(server, deadline, *, links=1):
    """Compare all observed outputs, including binaries and excluded links."""
    observed = {}
    candidates = []
    device = os.fstat(server).st_dev

    def entries(fd):
        with os.scandir(fd) as rows:
            for row in rows:
                if time.monotonic() >= deadline:
                    raise TimeoutError("manifest timed out")
                info = row.stat(follow_symlinks=False)
                require(info.st_dev == device, "unexpected volume")
                yield row.name, info

    for key, info in entries(server):
        require(
            re.fullmatch(r"[a-f0-9]{16}", key) and stat.S_ISDIR(info.st_mode),
            "unexpected unit",
        )
        observed[key] = identity(info)
        with opened(server, key) as unit, opened(unit, "out") as out:
            require(identity(os.fstat(unit)) == observed[key], "unit changed")
            observed[key, "out"] = identity(os.fstat(out))
            files = {}
            for name, item in entries(out):
                require(stat.S_ISREG(item.st_mode), "unexpected output type")
                observed[key, "out", name] = identity(item)
                files[name] = item
            if not files:
                continue
            with opened(unit, "fingerprint") as fp:
                observed[key, "fingerprint"] = identity(os.fstat(fp))
                fingerprints = {}
                for name, item in entries(fp):
                    require(stat.S_ISREG(item.st_mode), "unexpected fingerprint type")
                    observed[key, "fingerprint", name] = identity(item)
                    fingerprints[name] = item
                test = "test-lib-vis_gateway_server.json"
                if test not in fingerprints:
                    continue
                require(
                    [n for n in fingerprints if n.endswith(".json")] == [test],
                    "ambiguous unit",
                )
                with opened(fp, test, False) as source:
                    with os.fdopen(source, "rb", closefd=False) as data:
                        require(
                            0 < os.fstat(source).st_size <= 1024 * 1024,
                            "invalid fingerprint size",
                        )
                        try:
                            metadata = json.loads(data.read(1024 * 1024 + 1))
                        except (ValueError, RecursionError) as error:
                            raise OSError("invalid fingerprint") from error
                        require(
                            isinstance(metadata, dict)
                            and type(metadata.get("target")) is int,
                            "invalid fingerprint",
                        )
            stem = f"vis_gateway_server-{key}"
            if stem not in files:
                continue  # Cargo check does not necessarily produce a binary.
            require(files[stem].st_mode & 0o111, "unexpected test binary")
            for name, item in files.items():
                if item.st_nlink != links or item.st_mode & 0o111:
                    continue
                if re.fullmatch(
                    re.escape(stem) + r"\.[a-z0-9]+\.[a-z0-9]+\.rcgu\.o", name
                ):
                    candidates.append(
                        {
                            "path": f"debug/build/{SERVER}/{key}/out/{name}",
                            "device": item.st_dev,
                            "inode": item.st_ino,
                            "mtime_ns": item.st_mtime_ns,
                            "ctime_ns": item.st_ctime_ns,
                            "mode": item.st_mode,
                            "links": item.st_nlink,
                            "size": item.st_size,
                            "allocated": item.st_blocks * 512,
                        }
                    )
    return observed, sorted(candidates, key=lambda row: row["path"])


def inventory_digest(observed):
    ordered = sorted(
        (key if isinstance(key, tuple) else (key,), value)
        for key, value in observed.items()
    )
    return hashlib.sha256(json.dumps(ordered).encode()).hexdigest()


def locked_manifest(root, timeout=30):
    """Review only. Two matching scans cannot exclude arbitrary direct writers."""
    deadline = time.monotonic() + timeout
    with profile(root) as debug, cargo_locks(debug) as verify:
        with opened(debug, "build") as build, opened(build, SERVER) as server:
            before, files = inventory(server, deadline)
            name, fd = verify()
            kept, skipped = eligible(
                root / "target", files, deadline, (root / "target/debug" / name, fd)
            )
            verify()
            require(
                (before, files) == inventory(server, deadline),
                "outputs changed under Cargo locks",
            )
            if time.monotonic() >= deadline:
                raise TimeoutError("manifest timed out")
    return {
        "allowed": False,
        "reason": "Cargo locks do not exclude direct writers. Review only.",
        "target": str(root / "target"),
        "inventory_sha256": inventory_digest(before),
        "files": kept,
        "skipped": skipped,
        "count": len(kept),
        "allocated_bytes": sum(row["allocated"] for row in kept),
    }


def preview(root, timeout=30):
    deadline = time.monotonic() + timeout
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

    with profile(root) as debug, ExitStack() as stack:

        def directory(parent, name):
            return stack.enter_context(opened(parent, name))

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
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--manifest",
        action="store_true",
        help="summarize closed single-link gateway test objects older than 2h under Cargo locks; never delete",
    )
    args = parser.parse_args()
    try:
        report = (locked_manifest if args.manifest else preview)(
            Path(__file__).absolute().parents[1]
        )
    except OSError as error:
        raise SystemExit(f"Preview unavailable; cleanup refused: {error}") from error
    if args.manifest:
        del report["files"]
        report["skipped"] = len(report["skipped"])
    print(json.dumps(report, indent=2))
