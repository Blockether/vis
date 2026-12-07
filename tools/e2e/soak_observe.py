"""Read process and store measurements without modifying the gateway."""

import ctypes
from dataclasses import dataclass
import os
from pathlib import Path
import shutil
from statistics import median
import struct
import subprocess as sp
import sys
import time


DB_DIR = "sessions.sqlite"
MIB = 1024 * 1024


@dataclass(frozen=True)
class Process:
    pid: int
    parent: int
    rss: int
    started: str
    command: str

    @property
    def identity(self):
        return self.pid, self.started


def processes():
    """Use a single process snapshot. Do not count dead or zombie processes."""
    rows = sp.check_output(["/bin/ps", "-axww", "-o", "pid=,ppid=,rss=,stat=,lstart=,command="],
                           text=True, errors="replace")
    result = {}
    for line in rows.splitlines():
        fields = line.split(maxsplit=9)
        if len(fields) != 10 or fields[3][0] in "ZX":
            continue
        pid, parent, rss = map(int, fields[:3])
        result[pid] = Process(pid, parent, rss * 1024, " ".join(fields[4:9]), fields[9])
    return result


def descendants(rows, pid):
    parents = {}
    for row in rows.values():
        parents.setdefault(row.parent, []).append(row)
    tail = list(parents.get(pid, ()))
    result = []
    while tail:
        row = tail.pop()
        result.append(row)
        tail.extend(parents.get(row.pid, ()))
    return result


def descriptors(pid):
    proc = Path(f"/proc/{pid}/fd")
    if sys.platform == "linux":
        count = len(list(proc.iterdir()))
    else:
        lsof = shutil.which("lsof") or "/usr/sbin/lsof"
        data = sp.check_output([lsof, "-nP", "-p", str(pid), "-Ff"], text=True)
        count = sum(line.startswith("f") and line[1:].isdigit() for line in data.splitlines())
    if not count:
        raise RuntimeError("No gateway file descriptors were measured.")
    return count


class TaskInfo(ctypes.Structure):
    _fields_ = [("times", ctypes.c_uint64 * 6), ("counts", ctypes.c_int32 * 12)]


def threads(pid):
    if sys.platform == "linux":
        return len(list(Path(f"/proc/{pid}/task").iterdir()))
    info = TaskInfo()
    lib = ctypes.CDLL("/usr/lib/libproc.dylib", use_errno=True)
    size = lib.proc_pidinfo(pid, 4, ctypes.c_uint64(0), ctypes.byref(info), ctypes.sizeof(info))
    if size != ctypes.sizeof(info) or not info.counts[9]:
        raise OSError(ctypes.get_errno(), "Cannot read the gateway thread count.")
    return info.counts[9]


def size_of(path):
    try:
        return path.stat().st_size
    except FileNotFoundError:
        return 0


def wal_header(path):
    try:
        with path.open("rb") as stream:
            data = stream.read(32)
    except FileNotFoundError:
        return None
    if len(data) != 32:
        return None
    magic, _, page, seq, salt, _, _, _ = struct.unpack(">8I", data)
    if magic not in {0x377F0682, 0x377F0683} or page == 0:
        raise RuntimeError("The WAL has an invalid header.")
    return {"sequence": seq, "salt": salt, "page_bytes": page}


def storage(state):
    db = state / DB_DIR / "store.db"
    wal = db.with_name("store.db-wal")
    shm = db.with_name("store.db-shm")
    db_bytes, wal_bytes, shm_bytes = map(size_of, (db, wal, shm))
    journal_bytes = sum(size_of(path) for path in (state / "gateway" / "events").rglob("*")
                        if path.is_file())
    return {"db_bytes": db_bytes, "wal_bytes": wal_bytes, "shm_bytes": shm_bytes,
            "wal_header": wal_header(wal), "journal_bytes": journal_bytes,
            "store_bytes": db_bytes + wal_bytes + shm_bytes + journal_bytes}


def sample(pid, state):
    rows = processes()
    if pid not in rows:
        raise RuntimeError("The gateway exited during sampling.")
    children = descendants(rows, pid)
    rss = rows[pid].rss
    return {"rss_bytes": rss, "tree_rss_bytes": rss + sum(child.rss for child in children),
            "open_fds": descriptors(pid), "threads": threads(pid), "children": len(children),
            **storage(state)}


def until(label, probe, *, seconds):
    end = time.monotonic() + seconds
    while True:
        if value := probe():
            return value
        if time.monotonic() >= end:
            raise RuntimeError(f"Timed out: {label}.")
        time.sleep(0.06)


def trend(rows, metric, floor):
    """Fit the last two thirds of one boot, not across the restart."""
    if len(rows) < 6:
        return None
    tail = rows[len(rows) // 3:]
    slopes = [(b[metric] - a[metric]) / (b["elapsed"] - a["elapsed"])
              for i, a in enumerate(tail) for b in tail[i + 1:] if b["elapsed"] > a["elapsed"]]
    if not slopes:
        return None
    slope = median(slopes)
    width = max(1, len(tail) // 3)
    start = median([row[metric] for row in tail[:width]])
    middle = median([row[metric] for row in tail[width:-width]])
    end = median([row[metric] for row in tail[-width:]])
    delta = floor(start) if callable(floor) else floor
    fitted_change = slope * (tail[-1]["elapsed"] - tail[0]["elapsed"])
    return {"per_minute": 60 * slope, "start": start, "middle": middle, "end": end,
            "failed": start < middle < end and end - start >= delta and fitted_change >= delta}


def checkpointed(rows):
    """A WAL generation change or a live truncation proves WAL reuse."""
    headers = [row["wal_header"] for row in rows if row["wal_header"] is not None]
    generations = {(header["sequence"], header["salt"]) for header in headers}
    reset = any(a["wal_bytes"] > 0 and b["wal_bytes"] == 0
                for a, b in zip(rows, rows[1:]))
    return len(generations) > 1 or reset
