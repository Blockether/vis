"""Best-effort guest diagnostics and limits. The OS jail enforces access."""

import _thread
import functools
import os
import sys
import threading

TYPE_CHECKING = False
if TYPE_CHECKING:
    from typing import Any

THREAD_CAP = 100
# A checkout with build output has about a million entries, walked in seconds.
SCAN_CAP = 2_000_000
THREAD_ERROR = (
    f"the sandbox may run {THREAD_CAP} threads at once and they are all taken"
)
PROCESS_ERROR = (
    "vis sandbox: starting a process is refused here - every process this "
    "product runs is started by the host"
)
NATIVE_ERROR = (
    "vis sandbox: reaching a native symbol through ctypes is refused here - an "
    "extension module the interpreter imports is native code the host chose, "
    "and this is not"
)

_PROCESS = {
    "os.exec",
    "os.fork",
    "os.forkpty",
    "os.kill",
    "os.killpg",
    "os.posix_spawn",
    "os.spawn",
    "os.startfile",
    "os.startfile/2",
    "os.system",
    "pty.spawn",
    "subprocess.Popen",
    "os._exit",
}
_READ = {
    "os.chdir": (0, 1),
    "os.getxattr": (0,),
    "os.listxattr": (0,),
    "os.listdir": (0,),
    "os.scandir": (0,),
    "pathlib.Path.glob": (0,),
    "pathlib.Path.rglob": (0,),
    "glob.glob": (0,),
    "glob.glob/2": (0, 2, 3),
}
_WRITE = {
    "os.chflags": (0,),
    "os.chmod": (0, 2),
    "os.chown": (0, 3),
    "os.link": (0, 1, 2, 3),
    "os.mkdir": (0, 2),
    "os.remove": (0, 1),
    "os.removexattr": (0,),
    "os.rename": (0, 1, 2, 3),
    "os.rmdir": (0, 1),
    "os.setxattr": (0,),
    "os.symlink": (1, 2),
    "os.truncate": (0,),
    "os.utime": (0, 3),
    "shutil.copyfile": (1,),
    "shutil.copymode": (1,),
    "shutil.copystat": (1,),
    "shutil.move": (0, 1),
    "shutil.rmtree": (0, 1),
    "shutil.unpack_archive": (1,),
}
_WRITE_FLAGS = os.O_WRONLY | os.O_RDWR | os.O_CREAT | os.O_TRUNC | os.O_APPEND
_DESCRIPTORS = ("/dev/fd/", "/dev/stdout", "/dev/stderr", "/proc/self/fd/")
OUTPUT_ADVICE = (
    "Write the output with print() or sys.stdout: this session hands the block "
    "its output stream and does not let a block open the descriptor."
)
ROOTS_ADVICE = (
    "Use a path inside a root this session may read or write, as the session "
    "context lists it, or the bound host tool that owns that file."
)
_realpath = os.path.realpath


def advice(raw, canon):
    """Say what to do instead of the refused path."""
    for spelling in (raw, canon):
        if any(head in spelling for head in _DESCRIPTORS):
            return OUTPUT_ADVICE
    return ROOTS_ADVICE


def _roots(default, grants):
    paths = [*default, *grants]
    if any(
        not isinstance(p, str) or not os.path.isabs(p) or any(c in p for c in "\0\r\n")
        for p in paths
    ):
        raise ValueError("Supply absolute paths for the filesystem grants.")
    return tuple(os.path.normcase(_realpath(p)) for p in paths)


# Set only while session_processes hands descriptors to the gateway. Connects,
# binds and sends to other sockets stay blocked.
HANDOVER = threading.local()


def _channel_socket(event, args):
    """Whether the event belongs to the descriptor channel of this session."""
    if not getattr(HANDOVER, "active", False):
        return False
    if event == "socket.__new__":
        return True
    if event != "socket.sendmsg":
        return False
    try:
        mine = os.fstat(int(os.environ["VIS_FD_CHANNEL"]))
        used = os.fstat(args[0].fileno())
    except (KeyError, ValueError, OSError, AttributeError):
        return False
    return (mine.st_dev, mine.st_ino) == (used.st_dev, used.st_ino)


class Policy:
    def __init__(self, root, scratch, grants):
        self.read = _roots(
            [root, sys.base_prefix, sys.prefix, sys.executable], grants.get("read", [])
        )
        self.write = _roots([scratch], grants.get("write", []))
        self.local = threading.local()
        self.threads = threading.RLock()
        self.raw_threads = 0
        self.scan_lock = threading.Lock()
        self.remaining = None

    def check(self, event, path, writing=False):
        if path is None:
            path = "."
        if isinstance(path, int):
            # Descriptor-relative operations are checked by the OS jail.
            return
        raw = os.fsdecode(path)
        # On Windows realpath uses audited file-handle helpers. Do not recurse
        # while normalizing a path. OS checks still cover symlink races.
        self.local.canonicalizing = True
        try:
            canon = _realpath(raw)
        finally:
            self.local.canonicalizing = False
        key = os.path.normcase(canon)
        for root in self.write + (() if writing else self.read):
            if key == root or key.startswith(
                root if root.endswith(os.sep) else root + os.sep
            ):
                return
        mode = "writable" if writing else "readable"
        raise PermissionError(
            f"vis sandbox: {event} of {canon} is outside the {mode} roots. "
            + advice(raw, canon)
        )

    def audit(self, event, args):
        if event.startswith("socket.") and not _channel_socket(event, args):
            raise PermissionError(
                "This py3 session has no network access. Direct access to the Vis "
                "gateway is blocked. Use bound functions inside py3. "
                'Run print(await apropos("session")) to find them. '
                "Do not retry gateway requests through another client."
            )
        if event in _PROCESS:
            raise RuntimeError(PROCESS_ERROR)
        if event.startswith(("ctypes.", "cffi.")):
            raise RuntimeError(NATIVE_ERROR)
        if getattr(self.local, "canonicalizing", False):
            return
        if event == "open":
            path, mode, flags = args
            writing = bool(
                flags & _WRITE_FLAGS or mode and any(c in mode for c in "wax+")
            )
            self.check(event, path, writing)
        elif event == "import" and args[1] is not None:
            # CPython audits the load of extension modules separately.
            self.check(event, args[1])
        elif event in (
            "shutil.copyfile",
            "shutil.copymode",
            "shutil.copystat",
            "shutil.unpack_archive",
        ):
            self.check(event, args[0])
        if event in _WRITE:
            for i in _WRITE[event]:
                if i < len(args) and args[i] is not None:
                    self.check(event, args[i], True)
        elif event in _READ:
            for i in _READ[event]:
                if i < len(args) and (i == 0 or args[i] is not None):
                    self.check(event, args[i])
        elif event in ("_thread.start_new_thread", "_thread.start_joinable_thread"):
            # The wrappers below also cover Python versions without these events.
            if not getattr(self.local, "starting", False):
                self._allow_thread()

    def _allow_thread(self):
        if self.raw_threads + threading.active_count() >= THREAD_CAP:
            raise RuntimeError(THREAD_ERROR)

    def install_thread_cap(self):
        start = threading.Thread.start

        @functools.wraps(start)
        def start_thread(thread, *args, **kwargs):
            with self.threads:
                self._allow_thread()
                self.local.starting = True
                try:
                    return start(thread, *args, **kwargs)
                finally:
                    self.local.starting = False

        def wrap(start):
            @functools.wraps(start)
            def start_raw(func, /, *args, **kwargs):
                def run(*a, **k):
                    try:
                        return func(*a, **k)
                    finally:
                        with self.threads:
                            self.raw_threads -= 1

                with self.threads:
                    self._allow_thread()
                    self.raw_threads += 1
                    self.local.starting = True
                    try:
                        return start(run, *args, **kwargs)
                    except BaseException:
                        self.raw_threads -= 1
                        raise
                    finally:
                        self.local.starting = False

            return start_raw

        # The wrapper names the thread `thread`, because `self` is the policy.
        threading.Thread.start = start_thread  # pyright: ignore[reportAttributeAccessIssue]
        for name in ("start_new_thread", "start_new", "start_joinable_thread"):
            if hasattr(_thread, name):
                setattr(_thread, name, wrap(getattr(_thread, name)))

    def scan_boundary(self, active):
        with self.scan_lock:
            self.remaining = SCAN_CAP if active else None

    def install_scan_budget(self):
        scan, ls = os.scandir, os.listdir
        policy = self

        class Scan:
            def __init__(self, inner):
                self.inner = inner

            def __iter__(self):
                return self

            def __next__(self):
                item = next(self.inner)
                with policy.scan_lock:
                    if policy.remaining is None:
                        return item
                    if policy.remaining > 0:
                        policy.remaining -= 1
                        return item
                    warn = policy.remaining == 0
                    policy.remaining = -1
                self.close()
                if warn:
                    print(
                        f"\n[vis] Directory walks stopped after {SCAN_CAP} entries in this block, "
                        f"at the directory that contains {item.path!r}. The results are partial: "
                        "narrow the path or use grep."
                    )
                raise StopIteration

            def __enter__(self):
                return self

            def __exit__(self, *_):
                self.close()

            def close(self):
                self.inner.close()

        def scandir(path=None):
            return Scan(scan(path))

        def listdir(path=None):
            if self.remaining is None or isinstance(path, int):
                return ls(path)
            sys.audit("os.listdir", path)
            with scandir(path) as entries:
                return [item.name for item in entries]

        platform: Any = sys.modules[os.name]
        os.scandir = platform.scandir = scandir
        os.listdir = platform.listdir = listdir
