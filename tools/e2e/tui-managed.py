#!/usr/bin/env python3
"""Check the unchanged Vis launcher and TUI with an isolated Rust gateway."""

import argparse
from contextlib import contextmanager
import errno
import fcntl
from hashlib import sha256
import json
import os
from pathlib import Path
import pty
import runpy
import select
import shutil
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import termios
import time

sys.dont_write_bytecode = True
helpers = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
Gateway, unused_port, provider = (helpers[key] for key in ("Gateway", "unused_port", "provider"))
HOLD, QUEUED, TEXT, TOOL, MODEL = (helpers[key] for key in ("HOLD", "QUEUED", "TEXT", "TOOL", "MODEL"))
INPUT_NODES = json.loads((helpers["ROOT"] / "contract/fixtures/view.json").read_text())["input"]["nodes"]


def until(label, check):
    deadline = time.monotonic() + 30
    while time.monotonic() < deadline:
        if result := check():
            return result
        time.sleep(0.06)
    raise RuntimeError(f"Timed out: {label}.")


def linux_executable(proc, expected):
    try:
        executable = (proc / "exe").readlink()
        if executable.name == "rosetta":
            target = os.fsencode(expected)
            argv0 = (proc / "cmdline").read_bytes().split(b"\0", 1)[0]
            # The kernel names the translator as exe. Check the mapped guest file too.
            if argv0 == target:
                for row in (proc / "maps").read_bytes().splitlines():
                    fields = row.split(maxsplit=5)
                    if len(fields) == 6 and fields[1][2:3] == b"x" and fields[5] == target:
                        return expected
        return executable
    except OSError:
        return None


def darwin_group_exiting(pid):
    info = subprocess.run(["/bin/ps", "-ax", "-o", "pgid=,state="],
                          capture_output=True, text=True, check=True, timeout=5)
    return all(state.startswith("Z") or "E" in state
               for group, state in map(str.split, info.stdout.splitlines()) if group == str(pid))


class Terminal:
    def __init__(self, fd):
        self.fd = fd
        self.log = b""

    def drain(self):
        while select.select([self.fd], [], [], 0)[0]:
            try:
                data = os.read(self.fd, 65536)
                if not data:
                    return
                self.log = (self.log + data)[-4096:]
            except OSError as error:
                if error.errno == errno.EIO:
                    raise RuntimeError("The TUI closed its terminal.") from error
                raise

    def await_prompt(self, title):
        # Synchronize input after the background request has mounted the form.
        def mounted():
            self.drain()
            return title.encode() in self.log
        until("input form is ready for keystrokes", mounted)

    def send(self, keys):
        self.drain()
        os.write(self.fd, keys)

    def prompt(self, text):
        self.send(text.encode() + b"\r")


class Case:
    def __init__(self, args, provider_port, path):
        self.path = path
        self.state = path / "state"
        self.daemon_pids = set()
        self.port = unused_port()
        while self.port == provider_port:
            self.port = unused_port()
        for name in ("state", "user", "tmp", "bin", "work"):
            (path / name).mkdir()
        self.launcher = path / "bin/vis-agent"
        self.engine = path / "bin/vis-agent-native"
        shutil.copy2(args.launcher, self.launcher)
        shutil.copy2(args.binary, self.engine)
        if runtimes := getattr(args, "runtimes", None):
            shutil.copytree(runtimes, self.state / "runtimes")
        for name in ("inference", "tokenizer"):
            if (source := args.binary.parent / name).is_dir():
                shutil.copytree(source, self.engine.parent / name)
        shutil.copy2(args.tui, path / "bin/vis-tui")
        sound = "libjsound.dylib" if sys.platform == "darwin" else "libjsound.so"
        audio = args.tui.with_name(sound)
        if audio.is_file():
            shutil.copy2(audio, path / "bin" / sound)
        self.env = {
            "HOME": str(path / "user"), "VIS_HOME": str(self.state),
            "PATH": "/usr/bin:/bin", "TMPDIR": str(path / "tmp"),
            "TERM": "xterm-256color", "LANG": "en_US.UTF-8",
            "VIS_GATEWAY_START_PORT": str(self.port), "VIS_DB_PATH": str(self.state / "vis.mdb"),
            "VIS_GATEWAY_RESOURCES": str(args.resources),
        }
        (self.state / "config.yml").write_text(f"""providers:
  - id: script
    base_url: http://127.0.0.1:{provider_port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: {MODEL}
        is_tools_supported: true
""")
        self.gateway = Gateway(self.port, self.state)

    def registry(self):
        paths = list((self.state / "gateway/registry").glob("*.json"))
        paths = [path for path in paths if not path.name.endswith(".boot.json")]
        if not paths:
            return None
        (path,) = paths
        value = json.loads(path.read_text())
        assert value["port"] == self.port and value["host"] == "127.0.0.1"
        assert value["db"] == self.env["VIS_DB_PATH"]
        assert path.stem == sha256(value["db"].encode()).hexdigest()
        assert value["secret"] == (self.state / "gateway.token").read_text().strip()
        assert path.stat().st_mode & 0o777 == 0o600
        pid = value["pid"]
        self.daemon_pids.add(pid)
        return pid

    @contextmanager
    def registry_locked(self):
        lock_path, = self.state.joinpath("gateway/registry").glob("*.registry.lock")
        # The installed launcher and both gateways use POSIX record locks.
        with lock_path.open("r+b") as lock:
            fcntl.lockf(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
            yield

    def await_value(self, terminal, route, pred):
        def check():
            terminal.drain()
            try:
                result = self.gateway.send(route)
            except (OSError, RuntimeError):
                return None
            return result if pred(result) else None
        return until(route, check)

    @contextmanager
    def tui(self, *args):
        pid, fd = pty.fork()
        if pid == 0:
            try:
                os.chdir(self.path / "work")
                os.execve(self.launcher, [str(self.launcher), "tui", *args], self.env)
            except OSError:
                os._exit(127)
        terminal = Terminal(fd)
        try:
            fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("4H", 34, 120, 0, 0))
            yield terminal
        except BaseException:
            token = self.state / "gateway.token"
            log = terminal.log.replace(token.read_bytes().strip(), b"[token]") if token.exists() else terminal.log
            print(repr(log), file=sys.stderr)
            raise
        finally:
            os.close(fd)
            flags = os.WEXITED | os.WNOHANG | os.WNOWAIT
            deadline = time.monotonic() + 2
            while os.waitid(os.P_PID, pid, flags) is None and time.monotonic() < deadline:
                time.sleep(0.03)
            # Keep the PTY group ID reserved until its remaining clients stop.
            reap_flags = os.WNOHANG
            try:
                try:
                    os.killpg(pid, signal.SIGKILL)
                except PermissionError:
                    # macOS can refuse signals when every member is already exiting.
                    if sys.platform != "darwin" or not darwin_group_exiting(pid):
                        raise
                except ProcessLookupError:
                    if os.waitid(os.P_PID, pid, flags) is None:
                        try:
                            os.kill(pid, signal.SIGKILL)
                        except ProcessLookupError:
                            pass
                reap_flags = 0
            finally:
                os.waitpid(pid, reap_flags)

    def closed(self):
        with socket.socket() as sock:
            sock.settimeout(0.2)
            return sock.connect_ex(("127.0.0.1", self.port)) == errno.ECONNREFUSED

    def stop(self):
        pid = self.registry()
        subprocess.run([str(self.engine), "gateway", "stop"],
                       cwd=self.path / "work", env=self.env, check=True, timeout=15)
        until("stop removes discovery and closes its port", lambda: self.registry() is None and self.closed())
        if pid is not None:
            def exited():
                try:
                    os.kill(pid, 0)
                except ProcessLookupError:
                    return True
                return False
            until("the stopped daemon exits", exited)

    def daemon_executable(self, pid):
        if sys.platform == "darwin":
            info = subprocess.run(["/bin/ps", "-p", str(pid), "-o", "comm="],
                                  capture_output=True, text=True, timeout=5)
            return Path(info.stdout.strip()) if info.returncode == 0 else None
        return linux_executable(Path(f"/proc/{pid}"), self.engine)

    def cleanup(self):
        # Stop any daemon that still runs after it removes discovery.
        try:
            self.registry()
        finally:
            for pid in self.daemon_pids:
                if self.daemon_executable(pid) == self.engine:
                    try:
                        os.kill(pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass

    def kill(self, pid):
        if self.registry() == pid:
            try:
                os.kill(pid, signal.SIGKILL)
            except ProcessLookupError:
                pass


def exercise(case, *, stress_registry=False):
    admin = "/v1/admin/status"
    with case.tui() as terminal:
        first = case.await_value(terminal, "/readyz", lambda row: row.get("pid"))
        pid = first["pid"]
        assert case.registry() == pid
        case.await_value(terminal, admin, lambda row: row["client_leases"] > 0)
        # Session creation starts the worker and can wait for its first reply.
        created = case.gateway.send("/v1/sessions", {
            "channel": "tui", "root": str(case.path / "work"), "runtime_id": "python",
            "idempotency_key": "tui:managed", "provider": "script", "model": MODEL,
        }, timeout=60)
        sid = created["id"]
        # Lease the daemon while the PTYs take turns. Without it, an idle
        # managed daemon may stop in the interval between two attachments.
        case.gateway.send("/v1/clients", {"name": "managed-tui-keepalive", "pid": os.getpid()})
        registrations = case.gateway.send(admin)["client_registrations_total"]
    if stress_registry:
        with case.registry_locked(), case.tui("--session-id", sid) as terminal:
            assert case.gateway.send("/healthz")["pid"] == pid
            case.await_value(terminal, admin, lambda row: row["client_registrations_total"] > registrations)
            assert case.registry() == pid
        print("TUI: daemon reuse succeeded while the registry lock was busy", flush=True)
    base = f"/v1/sessions/{sid}/turns"
    with case.tui("--session-id", sid) as terminal:
        assert case.registry() == pid
        case.await_value(terminal, admin, lambda row: row["client_leases"] > 0)
        for count, (prompt, answer, trace_count) in enumerate([
            (TEXT, "Hello from the scripted provider.", 1),
            (TOOL, "The result is 42.", 2),
        ], start=1):
            terminal.prompt(prompt)
            turn = case.await_value(terminal, base, lambda row: len(row["turns"]) == count
                                    and row["turns"][-1]["status"] == "completed")["turns"][-1]
            detail = case.gateway.send(f"{base}/{turn['turn_id']}")
            iterations = case.gateway.send(f"{base}/{turn['turn_id']}?include=trace")["trace"]["iterations"]
            assert answer in json.dumps(detail["content"]), (detail, iterations)
            assert len(iterations) == trace_count
            if prompt == TOOL:
                form, = iterations[0]["forms"]
                assert form["tool_name"] == "py3" and form["stdout"].strip() == "42", form
        terminal.prompt(HOLD)
        held = case.await_value(terminal, base, lambda row: len(row["turns"]) == 3
                                and row["turns"][-1]["status"] == "streaming")["turns"][-1]
        terminal.prompt(QUEUED)
        queued = case.await_value(terminal, base + "?status=queued", lambda row: len(row["turns"]) == 1)
        assert QUEUED in json.dumps(queued)
        terminal.send(b"\x1b")
        case.await_value(terminal, f"{base}/{held['turn_id']}", lambda row: row["status"] == "cancelled")
    with case.tui("--session-id", sid) as terminal:
        assert case.registry() == pid
        case.await_value(terminal, admin, lambda row: row["client_leases"] > 0)
        terminal.prompt(TEXT)
        case.await_value(terminal, base, lambda row: any(
            turn["status"] == "completed" and turn["position"] > held["position"]
            and turn["request"] == TEXT for turn in row["turns"]))
        sessions = case.gateway.send("/v1/sessions?include=resume")
        assert any(row["id"] == sid for row in sessions["sessions"])
        rows = case.gateway.send(base)["turns"]
        assert held["turn_id"] in [row["turn_id"] for row in rows]
    print("TUI: managed start, reuse, text, jailed py3, queue, cancel, resume and list passed", flush=True)
    check_input(case, sid, pid)
    # The input owner is the gateway process. Keep a second request open when it dies.
    owner = case.gateway.send("/v1/clients", {"name": "dead-input-owner"})["client_id"]
    path = f"/v1/sessions/{sid}/views/input"
    request = case.gateway.send(path, {"title": "AbandonedFixture", "nodes": INPUT_NODES}, lease=owner)
    assert case.gateway.send(f"/v1/sessions/{sid}?include=input_views")["input_views"]["requests"][0]["id"] == request["request_id"]
    case.kill(pid)
    until("SIGKILL closes its port", case.closed)
    assert case.registry() == pid, "SIGKILL must leave a stale registry entry"
    with case.tui("--session-id", sid) as terminal:
        health = case.await_value(terminal, "/readyz", lambda row: row.get("pid") != pid)
        assert case.registry() == health["pid"]
        case.await_value(terminal, admin, lambda row: row["client_leases"] > 0)
        case.gateway.send("/v1/clients", {"name": "managed-tui-keepalive", "pid": os.getpid()})
    assert case.gateway.send(f"/v1/sessions/{sid}?include=input_views")["input_views"] == {"requests": []}
    assert case.gateway.send(f"/v1/sessions/{sid}")["awaiting_input_count"] == 0
    print("TUI: managed restart after SIGKILL passed; the dead owner has no pending form", flush=True)
    case.stop()
    print("TUI: managed stop removed discovery", flush=True)


def check_input(case, sid, pid):
    owner = case.gateway.send("/v1/clients", {"name": "managed-tui-input"})["client_id"]
    session_path = f"/v1/sessions/{sid}"
    path = f"{session_path}/views/input"
    title = "FixtureQuestion"
    try:
        with case.tui("--session-id", sid) as terminal:
            request = case.gateway.send(path, {"title": title, "nodes": INPUT_NODES}, lease=owner)
            result_path = f"{path}/{request['request_id']}"
            terminal.await_prompt(title)
            assert case.gateway.send(result_path, lease=owner) == {"answer": None}
            session = case.gateway.send(session_path)
            assert session["is_awaiting_input"] is True and session["awaiting_input_count"] == 1, session
            assert sid in [row["id"] for row in case.gateway.send("/v1/sessions")["awaiting"]]
        with case.tui("--session-id", sid) as terminal:
            assert case.registry() == pid
            terminal.await_prompt(title)
            terminal.send(b"Robin\t\r")

            def answer():
                terminal.drain()
                return case.gateway.send(result_path, lease=owner)["answer"]

            result = until("the input owner receives the TUI answer", answer)
            assert result["is_submitted"] and result["values"] == {"name": "Robin"}, result
            assert case.gateway.send(f"/v1/sessions/{sid}?include=input_views")["input_views"] == {"requests": []}
            case.await_value(terminal, session_path, lambda row:
                             row["is_awaiting_input"] is False and row["awaiting_input_count"] == 0)
            assert sid not in [row["id"] for row in case.gateway.send("/v1/sessions")["awaiting"]]
    finally:
        case.gateway.send(f"/v1/clients/{owner}", method="DELETE", lease=owner)
    print("TUI: input view remains open across client restart and takes the answer", flush=True)


def add_client_args(parser):
    for name in ("binary", "launcher", "tui", "resources", "runtimes"):
        parser.add_argument("--" + name, type=lambda s: Path(s).resolve(strict=True),
                            required=name in {"binary", "launcher", "tui", "resources"})


def check_client_args(parser, args):
    if not args.runtimes:
        parser.error("Supply --runtimes for the session package.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    add_client_args(parser)
    parser.add_argument("--stress-registry", action="store_true", help="Reuse the live daemon while its registry lock is busy.")
    args = parser.parse_args()
    check_client_args(parser, args)
    if not (sys.platform == "darwin" or sys.platform.startswith("linux")):
        parser.error("Use the macOS or Linux client with a jailed worker.")
    with tempfile.TemporaryDirectory(prefix="vg-tui-", dir="/tmp") as temp, provider() as provider_port:
        assert provider_port != 7890
        case = Case(args, provider_port, Path(temp).resolve())
        try:
            exercise(case, stress_registry=args.stress_registry)
        except BaseException:
            token = case.state / "gateway.token"
            logs = list((case.state / "logs").glob("*/gateway-boot-*.log"))
            logs.extend((case.path / "tmp").rglob("worker.log"))
            for log in sorted(logs):
                data = log.read_bytes()[-4096:]
                if token.exists():
                    data = data.replace(token.read_bytes().strip(), b"[token]")
                print(data.decode(errors="replace"), file=sys.stderr)
            raise
        finally:
            case.cleanup()


if __name__ == "__main__":
    main()
