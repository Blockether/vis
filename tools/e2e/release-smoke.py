"""Use an installed Vis release as a person would, with a loopback provider.

Start the selected engine as a gateway on its own port with the installed
VIS_HOME, make a session, run a text turn and a jailed runtime tool turn, check
the turn trace, and run the installed terminal client. Then open the session in
the terminal client through the installed command, type a prompt at once, and
check that the prompt becomes a turn of that session. The provider is the scripted
script on 127.0.0.1, so no request leaves the computer.
"""
import argparse
import json
import os
from pathlib import Path
import runpy
import subprocess
import sys
import tempfile
import threading
import time

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))


def selected_bundle(home):
    record = (home / "install" / "selected").read_text().split()
    names = [item.split("=", 1)[1] for item in record if item.startswith("bundle=")]
    if len(names) != 1:
        raise RuntimeError(f"No selected bundle in {home / 'install' / 'selected'}")
    return home / "install" / "bundles" / names[0]


class Terminal:
    """The installed command in a pseudo terminal: a Unix pty or a Windows ConPTY."""

    def __init__(self, argv, env, cwd):
        self.screen = bytearray()
        self.lock = threading.Lock()
        if os.name == "nt":
            # pywinpty gives a ConPTY. The workflow adds it with `uv run --with pywinpty`.
            import winpty

            self.process = winpty.PtyProcess.spawn(argv, cwd=str(cwd), env=env, dimensions=(34, 120))
            self.write = self.process.write
            read = lambda: self.process.read(65536).encode("utf-8", "replace")
        else:
            import fcntl
            import pty
            import struct
            import termios

            pid, fd = pty.fork()
            if pid == 0:
                try:
                    os.chdir(cwd)
                    os.execve(argv[0], argv, env)
                finally:
                    os._exit(127)
            fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("4H", 34, 120, 0, 0))
            self.pid, self.fd = pid, fd
            self.write = lambda text: os.write(fd, text.encode())
            read = lambda: os.read(fd, 65536)
        threading.Thread(target=self.pump, args=(read,), daemon=True).start()

    def pump(self, read):
        while True:
            try:
                data = read()
            except (OSError, EOFError):
                return
            if not data:
                return
            with self.lock:
                self.screen.extend(data)

    def shows(self, text):
        with self.lock:
            return text in self.screen

    def tail(self):
        with self.lock:
            return bytes(self.screen[-2048:])

    def close(self):
        if os.name == "nt":
            if self.process.isalive():
                self.process.terminate(force=True)
            return
        import signal

        try:
            os.kill(self.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        os.waitpid(self.pid, 0)
        os.close(self.fd)


# The scripted provider calls this tool for its scripted tool turn.
SCRIPTED_TOOL = "py3"


def session_runtime(host):
    """The runtime for the turns, and True when the scripted tool turn can run in it."""
    runtimes = [r for r in host.send("/v1/runtimes")["runtimes"] if r.get("available")]
    if not runtimes:
        raise RuntimeError("The installation has no available session runtime.")
    scripted = [r for r in runtimes if r.get("tool_name") == SCRIPTED_TOOL]
    return (scripted or runtimes)[0]["id"], bool(scripted)


def attach(host, home, project_dir, reply):
    """Open a session in the installed terminal client and type a prompt at once."""
    command = json.loads((home / "install" / "install.json").read_text())["command"]
    state = host.send("/v1/sessions", {
        "channel": "tui", "root": str(project_dir), "runtime_id": host.runtime_id,
        "idempotency_key": "tui:release-smoke", "provider": "script", "model": LIVE["MODEL"],
    })
    path = f"/v1/sessions/{state['id']}/turns"
    token = (home / "gateway.token").read_text().strip()
    env = {**host.env, "TERM": "xterm-256color", "VIS_GATEWAY_URL": host.url, "VIS_GATEWAY_TOKEN": token}
    leases = host.send("/v1/admin/status")["client_leases"]
    terminal = Terminal([command, "tui", "--session-id", state["id"]], env, project_dir)
    try:
        deadline = time.monotonic() + 60
        while host.send("/v1/admin/status")["client_leases"] <= leases:
            if time.monotonic() > deadline:
                raise RuntimeError("The terminal client did not register with the gateway.")
            time.sleep(0.05)
        # Type at once. The session can still be opening; the text must wait for it.
        terminal.write(LIVE["TEXT"] + "\r")
        deadline = time.monotonic() + 60
        while True:
            turns = host.send(path)["turns"]
            if turns and turns[-1]["status"] == "completed" and terminal.shows(reply.split()[-1].encode()):
                break
            if time.monotonic() > deadline:
                raise RuntimeError(f"The typed prompt did not become a turn of the session; {len(turns)} turns saved.")
            time.sleep(0.2)
        assert len(turns) == 1, turns
        assert reply in json.dumps(turns[0]["content"]), turns[0]
    except BaseException:
        print(repr(terminal.tail().replace(token.encode(), b"[token]")), file=sys.stderr)
        raise
    finally:
        terminal.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--home", type=Path, required=True, help="the VIS_HOME of the installation")
    args = parser.parse_args()
    home = args.home.resolve(strict=True)
    exe = ".exe" if os.name == "nt" else ""
    bundle = selected_bundle(home)
    args.binary = bundle / f"vis-agent-native{exe}"
    tui = bundle / f"vis-tui{exe}"
    with tempfile.TemporaryDirectory(prefix="vis-release-smoke-") as temp, LIVE["provider"]() as port:
        project_dir = Path(temp) / "project"
        project_dir.mkdir()
        # The placeholder credential only goes to the test server on loopback.
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
        pricing:
          input: 5
          output: 15
"""
        with LIVE["gateway"](args, home, Path(temp) / "user", reuse=True) as host:
            host.runtime_id, tool = session_runtime(host)
            LIVE["check"](host, project_dir.resolve(), "chat", text_only=not tool)
            if tool:
                # The harness config turns the jail on. The tool turn must run in it.
                listed = host.send("/v1/sessions")
                rows = listed["sessions"] if isinstance(listed, dict) else listed
                access = [host.send(f"/v1/sessions/{row['id']}/context").get("session_access")
                          for row in rows]
                assert {"is_jailed": True, "changes_require": "reload"} in access, access
                print(f"release smoke: {host.runtime_id}: text turn and jailed tool turn passed", flush=True)
            else:
                # The platform has no package of the scripted runtime at its pin.
                print(f"release smoke: {host.runtime_id}: text turn passed; "
                      f"no available runtime has the {SCRIPTED_TOOL} tool, so no tool turn", flush=True)
            reply = "Hello from the scripted provider." if tool else "Script reply."
            attach(host, home, project_dir.resolve(), reply)
            print("release smoke: a prompt typed in the terminal client became a turn", flush=True)
    version = subprocess.run([str(tui), "--version"], check=True, capture_output=True, text=True)
    if not version.stdout.strip() or version.stdout.strip() == "dev":
        raise RuntimeError(f"vis-tui has no release version: {version.stdout!r}")
    print(f"release smoke: vis-tui {version.stdout.strip()}", flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
