"""Read-only gates for the local Cargo object trial. No deletion entry point."""

import hashlib
import json
import os
import subprocess
import sys
import time
from contextlib import contextmanager

MIN_AGE_NS = 7200 * 10**9


def require(ok, message):
    if not ok:
        raise OSError(message)


def readers(raw):
    """Reject incomplete lsof records instead of treating them as closed files."""
    pid = fd = device = None
    for line in raw.splitlines():
        tag, value = line[:1], line[1:]
        if tag == b"p" and fd is None and value.isdigit():
            pid = int(value)
        elif tag == b"f" and pid and fd is None and value:
            fd = value
        elif tag == b"D" and fd and device is None:
            device = int(value, 16)
        elif tag == b"i" and device is not None and value.isdigit():
            yield pid, fd, (device, int(value))
            device = fd = None
        else:
            raise OSError("invalid lsof output")
    require(fd is None, "incomplete lsof output")


def busy(paths, control, deadline, *, pin=None):
    """Check only named files. Visibility is limited to the caller's lsof view."""
    require(sys.platform == "darwin", "open-file probe not validated on this OS")
    found = set()
    control, descriptor = control
    info = os.fstat(descriptor)
    sentinel = (
        os.getpid(),
        str(descriptor).encode(),
        (info.st_dev, info.st_ino),
    )
    for start in range(0, len(paths), 512):
        batch = paths[start : start + 512]
        remaining = deadline - time.monotonic()
        require(remaining > 0, "open-file scan timed out")
        try:
            result = subprocess.run(
                [
                    "/usr/sbin/lsof",
                    "-nP",
                    "-FpfDi",
                    "--",
                    control,
                    *[path for path, _ in batch],
                ],
                capture_output=True,
                timeout=min(remaining, 5),
                env={"LC_ALL": "C"},
            )
            records = set(readers(result.stdout))
        except (subprocess.TimeoutExpired, ValueError) as error:
            raise OSError("unreliable open-file scan") from error
        require(
            not result.stderr and sentinel in records,
            "missing lsof control or diagnostic",
        )
        keys = {key for _, key in batch}
        seen = set()
        for pid, fd, key in records:
            if key == sentinel[2]:
                continue
            require(key in keys, "unexpected open file")
            seen.add(key)
            if (pid, fd, key) != pin:
                found.add(key)
        # lsof returns one when at least one requested file has no users.
        require(result.returncode == int(seen != keys), "inconsistent lsof result")
        if pin is not None:
            require(pin in records, "missing pinned descriptor")
    return found


def eligible(target, rows, deadline, control):
    cutoff = time.time_ns() - MIN_AGE_NS
    paths = [
        (target / row["path"], (row["device"], row["inode"]))
        for row in rows
        if row["mtime_ns"] < cutoff
    ]
    opened = busy(paths, control, deadline) if paths else set()
    kept, skipped = [], {}
    for row in rows:
        if row["mtime_ns"] >= cutoff:
            skipped[row["path"]] = "age"
        elif (row["device"], row["inode"]) in opened:
            skipped[row["path"]] = "open"
        else:
            kept.append(row)
    return kept, skipped


def check_object(path, info, handle, control, deadline):
    key = info.st_dev, info.st_ino
    require(info.st_mtime_ns < time.time_ns() - MIN_AGE_NS, "object too recent")
    pin = os.getpid(), str(handle).encode(), key
    require(not busy([(path, key)], control, deadline, pin=pin), "object now open")


def announcement(plan, selected):
    rows = {row["path"]: row for row in plan["files"]}
    require(
        selected
        and len(set(selected)) == len(selected)
        and set(selected) <= rows.keys(),
        "invalid selection",
    )
    scope = [rows[name] for name in selected]
    binding = [plan["target"], plan["inventory_sha256"], scope]
    digest = hashlib.sha256(json.dumps(binding, sort_keys=True).encode()).hexdigest()
    notice = (
        f"Cargo cleanup in {plan['target']}: {len(scope)} vis-gateway-server test objects "
        f"older than 2 hours, estimated {sum(row['allocated'] for row in scope)} bytes, "
        f"manifest SHA256 {digest}. Start immediately after publication and revalidation."
    )
    return digest, notice


@contextmanager
def announced(plan, selected, publish, report):
    """The host supplies Council publication. A receipt is not a user ACK."""
    digest, notice = announcement(plan, selected)
    rows = {row["path"]: row for row in plan["files"]}
    report.clear()
    report.update(
        manifest=digest,
        removed=[],
        skipped={
            **plan["skipped"],
            **dict.fromkeys(rows.keys() - set(selected), "outside batch"),
        },
        failure=None,
        estimated_removed_bytes=0,
        measured_reclaimed_bytes=None,
    )
    try:
        receipt = publish(notice, ping="all")
        require(type(receipt) is int and receipt > 0, "Council publication failed")
        report["entry"] = receipt
        yield report["removed"]
    except BaseException as error:
        report["failure"] = str(error) or type(error).__name__
        raise
    finally:
        removed = set(report["removed"])
        for name in selected:
            if name in removed:
                report["estimated_removed_bytes"] += rows[name]["allocated"]
            else:
                report["skipped"][name] = "not removed"
