"""Preview all eligible gateway test objects on macOS.

Use --apply SHA256 with the exact digest from this preview. Never schedule
or auto-retry. Advisory locks and lsof cannot exclude direct writers. Trust the
local account and its private stage. Inspect a retained stage manually.
"""

import argparse
import ctypes
import json
import os
import signal
import sys
import time
from contextlib import ExitStack, contextmanager
from itertools import groupby, islice
from pathlib import Path

import build_policy
import build_preview
from build_preview import opened, require

BATCH_SIZE = 128
STAGE = ".vis-build-cleanup"


def exclusive_move(name, dest, *, src_dir_fd, dst_dir_fd):
    """Darwin renameatx_np with RENAME_EXCL. No replacing fallback."""
    require(sys.platform == "darwin", "unsupported move")
    rename = ctypes.CDLL(None, use_errno=True).renameatx_np
    rename.argtypes = [
        ctypes.c_int,
        ctypes.c_char_p,
        ctypes.c_int,
        ctypes.c_char_p,
        ctypes.c_uint,
    ]
    if rename(src_dir_fd, os.fsencode(name), dst_dir_fd, os.fsencode(dest), 0x4):
        code = ctypes.get_errno()
        raise OSError(code, os.strerror(code))


move = exclusive_move


@contextmanager
def staging(root, report, *, existing=False):
    with ExitStack() as stack:
        base = None
        for part in root.parts:
            base = stack.enter_context(opened(base, part, ancestor=True))
        build_preview.workspace(base)
        # Mark pending before mkdir: a signal may arrive before it returns.
        report["stage_directory"] = True
        if not existing:
            os.mkdir(STAGE, 0o700, dir_fd=base)
        fd = os.open(STAGE, os.O_DIRECTORY | os.O_NOFOLLOW | os.O_RDONLY, dir_fd=base)
        stack.callback(os.close, fd)
        info = os.fstat(fd)
        require(
            info.st_uid == os.getuid() and info.st_mode & 0o777 == 0o700, "unsafe stage"
        )
        try:
            yield fd
        finally:
            if not os.listdir(fd):
                require(
                    os.path.samestat(
                        info, os.stat(STAGE, dir_fd=base, follow_symlinks=False)
                    ),
                    "changed stage",
                )
                os.rmdir(STAGE, dir_fd=base)
                del report["stage_directory"]


def info_at(directory, name):
    return os.stat(name, dir_fd=directory, follow_symlinks=False)


def pin(stack, directory, name):
    fd = os.open(name, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK, dir_fd=directory)
    stack.callback(os.close, fd)
    return fd


def check_output(server, key, unit, output):
    require(
        os.path.samestat(info_at(server, key), os.fstat(unit))
        and os.path.samestat(info_at(unit, "out"), os.fstat(output)),
        "detached output",
    )


def restore(output, stage_fd, name, fd, relative, report, moved, bound):
    # Never overwrite a new output. A failed restore leaves the stage for inspection.
    try:
        staged = info_at(stage_fd, name)
    except FileNotFoundError:
        if os.fstat(fd).st_nlink == 0 and relative not in report["removed"]:
            report["removed"].append(relative)
        return
    if not os.path.samestat(staged, moved.get(name, os.fstat(fd))):
        raise OSError("unexpected object retained in stage")
    bound()
    try:
        exclusive_move(name, name, src_dir_fd=stage_fd, dst_dir_fd=output)
    except OSError as error:
        raise OSError("conflict retained in stage") from error


def remove_batch(root, server, stage_fd, before, batch, verify, deadline, report):
    key = Path(batch[0]).parts[3]
    out = (root / "target" / batch[0]).parent
    stage = root / STAGE
    with (
        opened(server, key) as unit,
        opened(unit, "out", ancestor=True) as output,
        ExitStack() as stack,
    ):
        require(not os.listdir(stage_fd), "occupied stage")
        require(
            build_preview.identity(os.fstat(output)) == before[key, "out"],
            "changed output",
        )
        handles = {}
        for relative in batch:
            name = Path(relative).name
            fd = pin(stack, output, name)
            info = os.fstat(fd)
            require(
                build_preview.identity(info) == before[key, "out", name],
                "changed handle",
            )
            handles[name] = (relative, fd, info)

        def bound():
            verify(restoring=True)
            check_output(server, key, unit, output)
            require(
                os.path.samestat(stage.lstat(), os.fstat(stage_fd)), "changed stage"
            )

        def probe(directory):
            lock, lock_fd = verify()
            control = root / "target/debug" / lock, lock_fd
            build_policy.check_objects(
                [
                    (directory / name, info, fd)
                    for name, (_, fd, info) in handles.items()
                ],
                control,
                deadline,
            )

        probe(out)
        verify()
        staged = {}
        moved = {}
        with ExitStack() as rollback:
            for name, (relative, fd, info) in handles.items():
                require(
                    build_preview.identity(info_at(output, name))
                    == build_preview.identity(info),
                    "changed during probe",
                )
                rollback.callback(
                    restore, output, stage_fd, name, fd, relative, report, moved, bound
                )
                check_output(server, key, unit, output)
                move(name, name, src_dir_fd=output, dst_dir_fd=stage_fd)
                now = info_at(stage_fd, name)
                moved[name] = now
                require(os.path.samestat(now, info), "wrong staged inode")
                require(
                    build_preview.identity(now)[3:] == build_preview.identity(info)[3:],
                    "changed staged file",
                )
                staged[name] = build_preview.identity(now)
                del before[key, "out", name]
            before[key, "out"] = build_preview.identity(os.fstat(output))
            probe(stage)
            require(
                build_preview.inventory(server, deadline)[0] == before,
                "changed during staging",
            )
            require(
                os.path.samestat(os.fstat(stage_fd), stage.lstat())
                and set(os.listdir(stage_fd)) == staged.keys(),
                "changed stage",
            )
            verify()
            for name, (relative, fd, info) in handles.items():
                verify()
                check_output(server, key, unit, output)
                require(
                    build_preview.identity(os.fstat(output)) == before[key, "out"],
                    "changed output",
                )
                require(
                    build_preview.identity(info_at(stage_fd, name)) == staged[name],
                    "changed stage",
                )
                require(
                    info.st_mtime_ns < time.time_ns() - build_policy.MIN_AGE_NS,
                    "object too recent",
                )
                os.unlink(name, dir_fd=stage_fd)
                report["removed"].append(relative)
                require(os.fstat(fd).st_nlink == 0, "unexpected surviving link")
            rollback.pop_all()


def batches(selected):
    for _, group in groupby(selected, key=lambda p: Path(p).parent):
        while batch := tuple(islice(group, BATCH_SIZE)):
            yield batch


def execute(root, plan, selected, report):
    require(selected, "empty selection")
    with build_policy.track_batch(plan, selected, report):
        deadline = time.monotonic() + 60
        with (
            build_preview.profile(root) as debug,
            build_preview.cargo_locks(debug) as locks,
            opened(debug, "build") as build,
            opened(build, build_preview.SERVER) as server,
        ):
            before, candidates = build_preview.inventory(server, deadline)
            require(
                build_preview.inventory_digest(before) == plan["inventory_sha256"],
                "stale plan",
            )
            valid = {row["path"]: row for row in candidates}
            rows = {row["path"]: row for row in plan["files"]}
            require(all(valid.get(p) == rows[p] for p in selected), "invalid candidate")

            def verify(*, restoring=False):
                require(restoring or time.monotonic() < deadline, "cleanup timed out")
                with (
                    build_preview.profile(root) as current,
                    opened(current, "build") as parent,
                    opened(parent, build_preview.SERVER) as live,
                ):
                    require(
                        os.path.samestat(os.fstat(live), os.fstat(server))
                        and os.path.samestat(os.fstat(debug), os.fstat(current)),
                        "changed workspace",
                    )
                return locks()

            verify()
            with staging(root, report) as stage_fd:
                for batch in batches(selected):
                    deadline = time.monotonic() + 60
                    remove_batch(
                        root, server, stage_fd, before, batch, verify, deadline, report
                    )
                    report["batches"] = report.get("batches", 0) + 1
                deadline = time.monotonic() + 60
                require(
                    build_preview.inventory(server, deadline)[0] == before,
                    "unexpected change",
                )
                verify()


def recover(root, report):
    """Only remove an empty stage or a proven redundant legacy rollback link."""
    deadline = time.monotonic() + 60
    with (
        build_preview.profile(root) as debug,
        build_preview.cargo_locks(debug) as verify,
        opened(debug, "build") as build,
        opened(build, build_preview.SERVER) as server,
        staging(root, report, existing=True) as stage_fd,
        ExitStack() as stack,
    ):
        names = os.listdir(stage_fd)
        require(len(names) <= 1, "ambiguous stage")
        report["recovered"] = 0
        if not names:
            verify()
            return
        name = names[0]
        before, rows = build_preview.inventory(server, deadline, links=2)
        matches = [row for row in rows if Path(row["path"]).name == name]
        require(len(matches) == 1, "no redundant test object")
        path = root / "target" / matches[0]["path"]
        key = path.parts[-3]
        unit = stack.enter_context(opened(server, key))
        output = stack.enter_context(opened(unit, "out"))
        fd = pin(stack, output, name)
        info = os.fstat(fd)
        expected = before[key, "out", name]
        require(
            build_preview.identity(info) == expected
            and build_preview.identity(info_at(stage_fd, name)) == expected,
            "unverified link",
        )
        lock, lock_fd = verify()
        build_policy.check_objects(
            [(path, info, fd)], (root / "target/debug" / lock, lock_fd), deadline
        )
        require(
            build_preview.inventory(server, deadline, links=2)[0] == before,
            "changed inventory",
        )
        with (
            build_preview.profile(root) as current,
            opened(current, "build") as parent,
            opened(parent, build_preview.SERVER) as live,
        ):
            require(
                os.path.samestat(os.fstat(current), os.fstat(debug))
                and os.path.samestat(os.fstat(live), os.fstat(server)),
                "changed workspace",
            )
        verify()
        check_output(server, key, unit, output)
        require(
            os.path.samestat(os.fstat(stage_fd), (root / STAGE).lstat())
            and os.listdir(stage_fd) == [name]
            and build_preview.identity(info_at(output, name)) == expected
            and build_preview.identity(info_at(stage_fd, name)) == expected,
            "changed link",
        )
        os.unlink(name, dir_fd=stage_fd)
        report["recovered"] = 1
        require(
            os.fstat(fd).st_nlink == 1
            and os.path.samestat(info_at(output, name), info),
            "changed output",
        )


def run(root, report, *, apply=None):
    plan = build_preview.locked_manifest(root)
    selected = tuple(row["path"] for row in plan["files"])
    digest = build_policy.batch_digest(plan, selected) if selected else None
    report.update(
        allowed=False,
        manifest=digest,
        eligible=len(selected),
        allocated_bytes=plan["allocated_bytes"],
        skipped=len(plan["skipped"]),
    )
    if apply is None:
        return
    require(digest and digest == apply, "manifest mismatch")
    details = {}
    try:
        execute(root, plan, selected, details)
    finally:
        report.update(
            removed=len(details.get("removed", [])),
            skipped=len(details.get("skipped", {})),
            batches=details.get("batches", 0),
            estimated_removed_bytes=details.get("estimated_removed_bytes", 0),
            measured_reclaimed_bytes=None,
            stage_retained="stage_directory" in details,
        )


def interrupt(*_):
    raise KeyboardInterrupt


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, allow_abbrev=False)
    modes = parser.add_mutually_exclusive_group()
    modes.add_argument("--apply", metavar="SHA256")
    modes.add_argument(
        "--recover",
        action="store_true",
        help="remove an empty stage or verified redundant rollback link only",
    )
    args = parser.parse_args()
    result = {}
    root = Path(__file__).absolute().parents[1]
    signal.signal(signal.SIGTERM, interrupt)
    try:
        if args.recover:
            recover(root, result)
        else:
            run(root, result, apply=args.apply)
    except (Exception, KeyboardInterrupt) as error:
        result["failure"] = type(error).__name__
        if isinstance(error, OSError) and error.errno is not None:
            result["errno"] = error.errno
        sys.exit(1)
    finally:
        print(json.dumps(result, indent=2))
