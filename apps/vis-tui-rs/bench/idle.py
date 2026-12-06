"""Measure client CPU in three quiet PTY workloads on macOS."""

import argparse
import copy
import ctypes as C
import errno
import fcntl
import json
import os
from pathlib import Path
import pty
import re
import select
import signal
import struct
import subprocess as sp
import termios
import time

import pyte


COLS, ROWS = 120, 40
PROC_PIDTASKINFO = 4
SESSION_ID = "c55b6250-1526-4b99-88a5-45eb99d89f51"
LIVE_ID = "a43e2fd6-ecf0-4202-8aca-dbfc0e447496"
SCENES = {"idle": "session", "turn": "turn-stream", "live": "live-motion"}
FRAME_END = b"\x1b[?2026l"
OSC_QUERY = re.compile(rb"\x1b\](10|11|111);\?(?:\x07|\x1b\\)")
DSR_QUERY = b"\x1b[?996n"


class TaskInfo(C.Structure):
    """Layout of Darwin's proc_taskinfo."""

    _fields_ = [(name, C.c_uint64) for name in (
        "virtual_size", "rss", "total_user", "total_system", "threads_user", "threads_system"
    )] + [(name, C.c_int32) for name in (
        "policy", "faults", "pageins", "cow_faults", "messages_sent", "messages_received",
        "syscalls_mach", "syscalls_unix", "csw", "threads", "running", "priority"
    )]


def task_info(pid):
    """Get current RSS, cumulative CPU nanoseconds and thread count."""
    result = TaskInfo()
    if LIBPROC.proc_pidinfo(pid, PROC_PIDTASKINFO, 0, C.byref(result), C.sizeof(result)) != C.sizeof(result):
        raise RuntimeError(f"proc_pidinfo failed for {pid}")
    return result


class Screen(pyte.Screen):
    def __init__(self, fd):
        super().__init__(COLS, ROWS)
        self.fd = fd

    def write_process_input(self, data):
        os.write(self.fd, data.encode())

    def report_device_status(self, mode, **_kwargs):
        super().report_device_status(mode)


class Terminal:
    def __init__(self, command, cwd, env, capture):
        self.started = time.monotonic()
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            try:
                # Set size on the child side so the first ioctl cannot race it.
                fcntl.ioctl(0, termios.TIOCSWINSZ, struct.pack("HHHH", ROWS, COLS, 0, 0))
                os.chdir(cwd)
                os.execvpe(command[0], command, env)
            except OSError as err:
                os.write(2, str(err).encode())
                os._exit(127)
        self.capture = capture
        self.screen = Screen(self.fd)
        self.stream = pyte.ByteStream(self.screen)
        self.tail = b""
        self.painted = self.started
        self.frames = 0

    def pump(self, timeout):
        if not select.select([self.fd], [], [], timeout)[0]:
            return False
        try:
            data = os.read(self.fd, 65536)
        except OSError as err:
            if err.errno != errno.EIO:
                raise
            data = b""
        if not data:
            raise RuntimeError(f"PTY closed; see {self.capture.name}")
        now = time.monotonic()
        self.capture.write(data)
        self.capture.flush()
        # Respond to color queries, including a query split across reads.
        window = self.tail + data
        for match in OSC_QUERY.finditer(window):
            if match.end() > len(self.tail):
                index = match.group(1)
                rgb = b"ffff/ffff/ffff" if index == b"10" else b"0000/0000/0000"
                os.write(self.fd, b"\x1b]" + index + b";rgb:" + rgb + b"\x1b\\")
        if any(match.end() > len(self.tail) for match in re.finditer(re.escape(DSR_QUERY), window)):
            os.write(self.fd, b"\x1b[?997;1n")
        for match in re.finditer(re.escape(FRAME_END), window):
            if match.end() > len(self.tail):
                self.frames += 1
                self.painted = now
        self.tail = window[-32:]
        self.stream.feed(data)
        return True

    def until(self, condition, timeout, label, after=0):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if self.painted > after and condition("\n".join(self.screen.display)):
                return self.painted
            self.pump(max(0, min(0.1, deadline - time.monotonic())))
        raise RuntimeError(f"Timed out: {label}; screen:\n" + "\n".join(self.screen.display))

    def quiet(self, seconds):
        deadline = time.monotonic() + seconds
        while time.monotonic() < deadline:
            self.pump(max(0, deadline - time.monotonic()))

    def send(self, keys):
        os.write(self.fd, keys)

    def close(self):
        try:
            os.killpg(self.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            # The group may be gone if the client exited before cleanup.
            try:
                os.kill(self.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
        os.close(self.fd)
        os.waitpid(self.pid, 0)


def write_world(scene, path):
    world = json.loads(Path(f"e2e/worlds/{SCENES[scene]}.json").read_text())
    for exchange in world["exchanges"][:]:
        request = exchange["request"]
        response = exchange["response"]
        if scene == "idle" and request["path"] == "/v1/attach":
            # The next registration needs a navigation key. Keep the stream
            # open after the first registration without that key.
            chunks = response["chunks"]
            first = next(c["after_request"] for c in chunks if c.get("after_request") is not None)
            stop = next((i for i, c in enumerate(chunks)
                         if c.get("after_request") not in (None, first)), len(chunks))
            response["chunks"] = chunks[:stop]
        if scene == "live" and request["path"] == "/v1/events":
            # Keep the open panel, but stop before the gated progress update.
            chunks = response["chunks"]
            stop = next((i for i, c in enumerate(chunks) if c.get("after_step")), len(chunks))
            response["chunks"] = chunks[:stop]
        if scene == "turn" and request["path"] == "/v1/events":
            # Keep each ready frame and the first turn start, but no deltas or completion.
            frames = []
            buffer = []
            for chunk in response["chunks"]:
                buffer.append(chunk)
                if chunk["data"] == "\n":
                    if any(c["data"].startswith(("event: subscription.ready", "event: turn.started"))
                           for c in buffer):
                        frames.extend(buffer)
                    buffer = []
            assert frames
            response["chunks"] = frames
        if scene == "turn" and request["method"] == "GET" and "/turns/" in request["path"]:
            # The captured probes see a finished turn. In this workload it stays active.
            data = json.loads(response["data"])
            if "status" in data:
                data["status"] = "running"
                response["data"] = json.dumps(data)
        # The installed native release does not send the newer optional query fields.
        query = [pair for pair in request.get("query", [])
                 if pair not in (["include", "resume"], ["attachments", "descriptors"])]
        if query != request.get("query", []):
            alias = copy.deepcopy(exchange)
            alias["request"]["query"] = query
            world["exchanges"].append(alias)
    path.write_text(json.dumps(world, ensure_ascii=False))


def start_workload(terminal, scene):
    def wait_text(text):
        terminal.until(lambda screen: text in screen, 120, text)

    if scene == "live":
        wait_text("The report board is ready.")
        terminal.send(b"\x18b")
        wait_text("side panel")
        terminal.send(b"p")
        wait_text("Checking the records")
        wait_text("⠋")
    else:
        wait_text("Scratch pad")
        if scene == "turn":
            wait_text("No git")
            terminal.send(b"Show the sample result\r")
            wait_text("C-g / Esc cancel")


def trial(client, tuidiff, scene, seconds, settle, out):
    world = out / "world.json"
    write_world(scene, world)
    env = os.environ | {"VIS_HOME": str(out), "TERM": "xterm-256color", "COLORTERM": "truecolor",
                        "VIS_TUI_LOCAL_GATEWAY": "", "TZ": "UTC"}
    for key in ("VIS_GATEWAY_URL", "VIS_GATEWAY_TOKEN", "VIS_TUI_CLOCK"):
        env.pop(key, None)
    with (out / "pty.log").open("wb") as capture:
        server = sp.Popen([tuidiff, "gateway", "replay", str(world), "--port", "0"],
                          stderr=sp.PIPE, text=True)
        terminal = None
        try:
            if not select.select([server.stderr], [], [], 30)[0]:
                raise RuntimeError("replay gateway did not start")
            line = server.stderr.readline().strip()
            if not line.startswith("Gateway: http://127.0.0.1:"):
                raise RuntimeError(line)
            url = line.removeprefix("Gateway: ")
            sid = LIVE_ID if scene == "live" else SESSION_ID
            flags = ["--gateway", url, "--gateway-token", "fixture", "--session-id", sid]
            terminal = Terminal([client, *flags], Path.cwd(), env, capture)
            start_workload(terminal, scene)
            terminal.quiet(settle)
            marker = {"idle": "Scratch pad", "turn": "C-g / Esc cancel", "live": "Checking the records"}[scene]
            if marker not in "\n".join(terminal.screen.display):
                raise RuntimeError(f"Expected {marker} at start of sample")
            before = task_info(terminal.pid)
            frames = terminal.frames
            started = time.monotonic()
            terminal.quiet(seconds)
            after = task_info(terminal.pid)
            elapsed = time.monotonic() - started
            if marker not in "\n".join(terminal.screen.display):
                raise RuntimeError(f"Expected {marker} at end of sample")
            cpu_ns = (after.total_user - before.total_user) + (after.total_system - before.total_system)
            return {"idle_pct": cpu_ns / elapsed / 1e7, "cpu_ms": cpu_ns / 1e6,
                    "frames": terminal.frames - frames, "seconds": elapsed,
                    "context_switches": after.csw - before.csw}
        finally:
            if terminal:
                terminal.close()
            server.terminate()
            _, errors = server.communicate(timeout=10)
            (out / "gateway.log").write_text(errors)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--client", type=Path, required=True)
    parser.add_argument("--tuidiff", type=Path, default=Path("target/release/tuidiff"))
    parser.add_argument("--scene", choices=SCENES, required=True)
    parser.add_argument("--seconds", type=float, default=60)
    parser.add_argument("--settle", type=float, default=3)
    parser.add_argument("--out", type=Path, required=True, help="new output directory")
    args = parser.parse_args()
    if args.seconds <= 0 or args.settle < 0:
        parser.error("needs positive sample time and nonnegative settle time")
    args.out = args.out.resolve()
    args.out.mkdir()
    result = trial(str(args.client.resolve(strict=True)), str(args.tuidiff.resolve(strict=True)),
                   args.scene, args.seconds, args.settle, args.out)
    text = json.dumps(result, indent=2)
    (args.out / "metrics.json").write_text(text + "\n")
    print(text)


if __name__ == "__main__":
    LIBPROC = C.CDLL("/usr/lib/libproc.dylib")
    LIBPROC.proc_pidinfo.argtypes = C.c_int, C.c_int, C.c_uint64, C.c_void_p, C.c_int
    main()
