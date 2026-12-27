"""Session descriptors, filesystem grants and the network-off asyncio wakeup."""

import functools
import io
import os
import sys
from pathlib import Path

from session_policy import Policy

MODES = {"read-only": "read", "read-write": "write"}


class WakeupPipe(io.FileIO):
    recv = io.FileIO.read
    send = io.FileIO.write

    def fileno(self):
        return -1 if self.closed else super().fileno()


def _object(value, what):
    """Return one JSON object; refuse null, arrays and scalars."""
    if type(value) is not dict:
        raise ValueError(f"Supply an object for {what}.")
    return value


def _grants(context):
    """Project only explicit filesystem capabilities from the gateway snapshot."""
    _object(context, "session context")
    rows = _object(context.get("filesystem", {}), "filesystem")
    access = _object(context.get("access", {}), "access")
    modes = _object(access.get("filesystem", {}), "access filesystem")
    paths = {}
    seen = set()
    for name, row in rows.items():
        if type(name) is not str or not name.strip():
            raise ValueError("Supply a non-empty filesystem ID.")
        path = _object(row, "filesystem root").get("path")
        if (
            type(path) is not str
            or not os.path.isabs(path)
            or (os.name == "nt" and not os.path.splitdrive(path)[0])
            or any(c in path for c in "\0\r\n")
        ):
            raise ValueError(f"Supply an absolute path for filesystem root {name!r}.")
        key = os.path.normcase(os.path.normpath(path))
        if key in seen:
            raise ValueError("Filesystem roots cannot share a path.")
        seen.add(key)
        paths[name] = path

    grants = {"read": [], "write": []}
    for name, mode in modes.items():
        if name not in paths:
            raise ValueError(f"The access map names no filesystem root {name!r}.")
        if type(mode) is not str or mode not in MODES:
            raise ValueError(f"Unknown filesystem grant mode: {mode!r}.")
        grants[MODES[mode]].append(paths[name])
    return grants


def install_home_paths():
    """Expand a leading `~` that code passes to `Path`, never a name from disk."""
    heads = ("~/", "~\\") if os.name == "nt" else ("~/",)
    init, with_segments = Path.__init__, Path.with_segments
    reduce = Path.__reduce__

    def short(args):
        return (
            args
            and isinstance(args[0], str)
            and (args[0] == "~" or args[0].startswith(heads))
        )

    @functools.wraps(init)
    def expanded(self, *args, **kwargs):
        if short(args):
            args = (os.path.expanduser(args[0]), *args[1:])
        init(self, *args, **kwargs)

    @functools.wraps(with_segments)
    def literal(self, *args):
        # pathlib builds the results of iterdir, glob and parent through here.
        if short(args):
            args = ("./" + args[0], *args[1:])
        return with_segments(self, *args)

    @functools.wraps(reduce)
    def reduced(self):
        # Python 3.12 copies and pickles a path from its bare parts.
        kind, args = reduce(self)
        return kind, ("./" + args[0], *args[1:]) if short(args) else args

    Path.__init__, Path.with_segments = expanded, literal
    Path.__reduce__ = reduced


class Platform:
    def __init__(self, scratch, root):
        self.scratch = scratch
        self.root = root
        self.policy = Policy(root, scratch, {})
        self.policy.install_thread_cap()
        self.policy.install_scan_budget()
        install_home_paths()
        sys.addaudithook(self.policy.audit)

    def grants(self, context):
        """Prepare replacement permissions without changing the active policy."""
        checked = Policy(self.root, self.scratch, _grants(context))
        return checked.read, checked.write
