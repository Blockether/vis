"""Report allocated space in the shared Cargo target on macOS and Linux.

Run python3 scripts/build_space.py [--json]. For a local Vis schedule, copy
this file to .vis/extensions/build_space.py, append `ext = make_extension()`
and run /reload. Review and refresh that copy when changing the monitor.
"""

import argparse
import json
import os
import stat
import time
from collections import Counter
from pathlib import Path

GIB = 1024**3
LEVELS = ("normal", "observe", "warn", "plan cleanup", "consider pausing heavy builds")


def pressure(used, free):
    size = 0 if used is None else sum(used >= n * GIB for n in (40, 60, 80, 100))
    available = 0
    if free is not None:
        for level, limit in enumerate((40, 20, 10), 2):
            if free <= limit * GIB:
                available = level
    return size, available


def measure(root, timeout=30):
    """Take a best-effort snapshot without following links or crossing mounts."""
    deadline = time.monotonic() + timeout
    target = root / "target"
    issues = set()
    totals = Counter()
    links = set()
    used = None
    volume = target

    def walk(fd, path, depth):
        nonlocal used
        with os.scandir(fd) as entries:
            for entry in entries:
                if time.monotonic() >= deadline:
                    raise TimeoutError
                try:
                    info = entry.stat(follow_symlinks=False)
                    if info.st_dev != device:
                        continue
                    directory = stat.S_ISDIR(info.st_mode)
                    if not directory and info.st_nlink > 1:
                        if info.st_ino in links:
                            continue
                        links.add(info.st_ino)
                    used += info.st_blocks * 512
                    if directory:
                        if depth >= 64:
                            issues.add("depth limit")
                            continue
                        before = used
                        child = os.open(entry.name, flags, dir_fd=fd)
                        try:
                            opened = os.fstat(child)
                            if not os.path.samestat(info, opened):
                                issues.add("directory changed")
                                continue
                            name = f"{path}/{entry.name}" if depth < 2 else path
                            walk(child, name, depth + 1)
                            if depth < 2:
                                totals[name] = used - before + info.st_blocks * 512
                        finally:
                            os.close(child)
                except TimeoutError:
                    raise
                except OSError as exc:
                    issues.add(type(exc).__name__)

    def available_bytes(path_or_fd):
        try:
            disk = os.statvfs(path_or_fd)
            return disk.f_bavail * disk.f_frsize
        except OSError:
            issues.add("free space unknown")
            return None

    flags = os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW
    try:
        fd = os.open(target, flags)
    except OSError as exc:
        issues.add(f"target: {type(exc).__name__}")
        volume = root
        free = available_bytes(root)
    else:
        try:
            initial = os.fstat(fd)
            device = initial.st_dev
            used = initial.st_blocks * 512
            walk(fd, "target", 0)
        except TimeoutError:
            issues.add("scan timed out")
        except OSError as exc:
            issues.add(type(exc).__name__)
        finally:
            free = available_bytes(fd)
            os.close(fd)
    size, available = pressure(used, free)
    level = LEVELS[max(size, available)]
    return {
        "measured_at": time.time_ns() // 1_000_000,
        "target_bytes": used,
        "available_bytes": free,
        "volume_path": str(volume),
        "directories_bytes": dict(totals.most_common(10)),
        "issues": sorted(issues),
        "level": "incomplete" if issues and level == "normal" else level,
        "target_level": LEVELS[size] if used is not None else "unknown",
        "free_level": LEVELS[available] if free is not None else "unknown",
    }


def summary(report):
    def gib(value):
        return "unknown" if value is None else f"{value / GIB:.2f} GiB"

    lines = [
        f"Cargo: {report['level']}. Target: {gib(report['target_bytes'])}. "
        f"Available: {gib(report['available_bytes'])} ({report['volume_path']})."
    ]
    if report["issues"]:
        lines.append("Partial measurement: " + ", ".join(report["issues"]))
    lines.extend(
        f"{name}: {gib(value)}" for name, value in report["directories_bytes"].items()
    )
    return "\n".join(lines)


def notification(report, state):
    """Send one push per pressure transition, including recovery."""
    current = [report["target_level"], report["free_level"], bool(report["issues"])]
    previous = state.get("pressure", ["normal", "normal", False])
    text = summary(report)
    if previous == current:
        return "[SILENT] " + text
    state.set("pressure", current)
    return text


def make_extension():
    from blockether.vis import Extension, context, state

    extension = Extension(
        "build-space",
        description="Monitor shared Cargo disk usage.",
        permissions={
            "files": [
                {
                    "path": "${root}/target",
                    "mode": "read",
                    "reason": "Measure Cargo build output.",
                }
            ]
        },
    )

    @extension.automation(
        "monitor",
        name="Vis: Cargo disk usage",
        triggers=[{"kind": "every", "seconds": 1800}],
        session="temporary",
        push=True,
        enabled=True,
    )
    def monitor(ctx):
        """Report changes in Cargo disk pressure every 30 minutes."""
        return notification(measure(context.project_root()), state)

    return extension


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--json", action="store_true")
    args = parser.parse_args()
    report = measure(Path(__file__).resolve().parents[1])
    print(json.dumps(report) if args.json else summary(report))
