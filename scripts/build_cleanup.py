"""Preview one small batch of gateway test objects on macOS.

Publish notice to Council (ping all) before --apply SHA256 --entry NUMBER.
The operator attests publication; this tool cannot verify Council. Never schedule
or auto-retry. Advisory locks and lsof cannot exclude direct writers. Trust the
local account and its private stage. Inspect a retained stage manually.
"""

import argparse
import ctypes
import json
import os
import sys
import time
from contextlib import ExitStack, contextmanager
from pathlib import Path

import build_policy
import build_preview
from build_preview import opened, require

LIMIT = 32
STAGE = ".vis-build-cleanup"


def move(name, dest, *, src_dir_fd, dst_dir_fd):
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


@contextmanager
def staging(root, report):
    with ExitStack() as stack:
        base = None
        for part in root.parts:
            base = stack.enter_context(opened(base, part, ancestor=True))
        build_preview.workspace(base)
        os.mkdir(STAGE, 0o700, dir_fd=base)
        report["stage_directory"] = str(root / STAGE)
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


def remove(root, server, stage_fd, before, relative, verify, deadline, report):
    stage = root / STAGE
    out = (root / "target" / relative).parent
    key, name = out.parent.name, Path(relative).name
    expected = before[key, "out", name]
    deleted = report["removed"]
    with (
        opened(server, key) as unit,
        opened(unit, "out", ancestor=True) as output,
        ExitStack() as stack,
    ):
        require(
            build_preview.identity(os.fstat(output)) == before[key, "out"],
            "changed output",
        )
        fd = os.open(name, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK, dir_fd=output)
        stack.callback(os.close, fd)
        require(build_preview.identity(os.fstat(fd)) == expected, "changed handle")
        require(not os.listdir(stage_fd), "occupied stage")
        source = os.stat(name, dir_fd=output, follow_symlinks=False)
        require(
            build_preview.identity(source) == expected,
            "changed source",
        )
        lock, lock_fd = verify()
        control = root / "target/debug" / lock, lock_fd
        build_policy.check_object(out / name, source, fd, control, deadline)
        require(
            build_preview.identity(os.stat(name, dir_fd=output, follow_symlinks=False))
            == expected,
            "changed during probe",
        )
        verify()
        try:
            move(name, name, src_dir_fd=output, dst_dir_fd=stage_fd)
            staged = os.stat(name, dir_fd=stage_fd, follow_symlinks=False)
            require(os.path.samestat(staged, os.fstat(fd)), "wrong staged inode")
            require(
                build_preview.identity(staged)[3:] == expected[3:],
                "changed staged file",
            )
            del before[key, "out", name]
            before[key, "out"] = build_preview.identity(os.fstat(output))
            build_policy.check_object(stage / name, staged, fd, control, deadline)
            require(
                build_preview.inventory(server, deadline)[0] == before,
                "changed during staging",
            )
            require(
                build_preview.identity(
                    os.stat(name, dir_fd=stage_fd, follow_symlinks=False)
                )
                == build_preview.identity(staged),
                "changed during probe",
            )
            verify()
            require(
                os.listdir(stage_fd) == [name]
                and build_preview.identity(
                    os.stat(name, dir_fd=stage_fd, follow_symlinks=False)
                )
                == build_preview.identity(staged),
                "changed stage",
            )
            os.unlink(name, dir_fd=stage_fd)
            deleted.append(relative)
        except BaseException:
            if not os.listdir(stage_fd):
                # Interrupted after unlink or before rename.
                if os.fstat(fd).st_nlink == 0 and relative not in deleted:
                    deleted.append(relative)
                raise
            report["stage"] = name
            # Restore without replacing a concurrent writer's entry.
            # A failed restore leaves the object in private staging.
            try:
                os.link(
                    name,
                    name,
                    src_dir_fd=stage_fd,
                    dst_dir_fd=output,
                    follow_symlinks=False,
                )
            except OSError as error:
                raise OSError(f"{name} retained in stage") from error
            # Never unlink a second time on the error path.
            raise
        require(os.fstat(fd).st_nlink == 0, "unexpected surviving link")


def execute(root, plan, selected, publish, report):
    require(0 < len(selected) <= LIMIT, "invalid batch size")
    with build_policy.announced(plan, selected, publish, report):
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

            def verify():
                require(time.monotonic() < deadline, "cleanup timed out")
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
                for relative in selected:
                    require(
                        build_preview.inventory(server, deadline)[0] == before,
                        "changed inventory",
                    )
                    remove(
                        root,
                        server,
                        stage_fd,
                        before,
                        relative,
                        verify,
                        deadline,
                        report,
                    )
                require(
                    build_preview.inventory(server, deadline)[0] == before,
                    "unexpected change",
                )
                verify()


def run(root, report, *, apply=None, entry=None):
    require((apply is None) == (entry is None), "supply both --apply and --entry")
    plan = build_preview.locked_manifest(root)
    batch = sorted(plan["files"], key=lambda row: -row["allocated"])[:LIMIT]
    selected = tuple(row["path"] for row in batch)
    if not selected and apply is None:
        report.update(plan)
        return
    digest, notice = build_policy.announcement(plan, selected)
    if apply is None:
        report.update(
            allowed=False,
            manifest=digest,
            notice=notice,
            files=batch,
            eligible=plan["count"],
            skipped=plan["skipped"],
        )
        return
    require(digest == apply, "announcement mismatch")

    def attested(message, *, ping):
        require(message == notice and ping == "all", "changed notice")
        return entry

    execute(root, plan, selected, attested, report)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, allow_abbrev=False)
    parser.add_argument("--apply", metavar="SHA256")
    parser.add_argument("--entry", type=int, metavar="NUMBER")
    args = parser.parse_args()
    result = {}
    try:
        run(Path(__file__).absolute().parents[1], result, **vars(args))
    except (OSError, KeyboardInterrupt) as error:
        result["failure"] = str(error) or type(error).__name__
        sys.exit(1)
    finally:
        print(json.dumps(result, indent=2))
