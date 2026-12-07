"""Give a gateway under test a disposable home and stop it cleanly."""
import contextlib
import errno
import http.client
import json
import os
from pathlib import Path
import signal
import socket
import subprocess
import tempfile
import time
import uuid



HOST, PORT = "127.0.0.1", int(os.getenv("VIS_GOLDEN_SHADOW_PORT", "17890"))
if not 0 < PORT <= 65535 or PORT == 7890:
    raise ValueError("Use a private loopback port other than 7890 for the recorder.")
ROOT = Path(__file__).resolve().parents[2]


def group_exists(pid):
    # On macOS killpg(..., 0) can return EPERM when the last member is exiting.
    rows = subprocess.check_output(["/bin/ps", "-ax", "-o", "pgid=,stat="], text=True)
    return any(group == str(pid) and not state.startswith("Z")
               for group, state in (row.split() for row in rows.splitlines()))


def stop(child):
    """Signal only the process group created for this invocation."""
    for sig, timeout in [(signal.SIGTERM, 5), (signal.SIGKILL, 5)]:
        if not group_exists(child.pid):
            child.wait()
            return
        try:
            os.killpg(child.pid, sig)
        except ProcessLookupError:
            pass
        except PermissionError:
            # macOS can return EPERM if the group exits after the check.
            if group_exists(child.pid):
                raise
            child.wait()
            return
        until = time.monotonic() + timeout
        while time.monotonic() < until:
            child.poll()
            if not group_exists(child.pid):
                child.wait()
                return
            time.sleep(0.05)
    raise RuntimeError("gateway process group still exists")


def ready(child, token, port=PORT, timeout=90):
    deadline = time.monotonic() + timeout
    while child.poll() is None and time.monotonic() < deadline:
        conn = http.client.HTTPConnection(HOST, port, timeout=1)
        try:
            conn.request("GET", "/readyz", headers={
                "X-Vis-Gateway-Secret": token,
                "X-Vis-Suppress-Registry-Recovery": "true",
            })
            response = conn.getresponse()
            raw = response.read(65536)
            if response.status == 200:
                body = json.loads(raw)
                if (body.get("pid"), body.get("secret_match"), body.get("status")) == (
                    child.pid, True, "ok"
                ):
                    return body["protocol"]
        except (OSError, ValueError, http.client.HTTPException):
            pass
        finally:
            conn.close()
        time.sleep(0.1)
    raise RuntimeError(f"gateway did not become ready (exit={child.poll()})")


def wait_extensions(child, token, protocol):
    """Record stable replies after the gateway prepares its extension catalog."""
    deadline = time.monotonic() + 30
    while child.poll() is None and time.monotonic() < deadline:
        conn = http.client.HTTPConnection(HOST, PORT, timeout=1)
        try:
            conn.request("GET", "/v1/admin/status", headers={
                "X-Vis-Gateway-Secret": token,
                "X-Vis-Protocol": str(protocol["protocol"]),
                "X-Vis-Min-Gateway-Protocol": str(protocol["min_gateway"]),
            })
            response = conn.getresponse()
            if response.status != 200:
                raise RuntimeError(f"admin status returned {response.status}")
            body = json.loads(response.read(65536))
            if (body.get("pid") == child.pid and
                    body.get("extensions", {}).get("stage") in {"ready", "failed"}):
                return
        finally:
            conn.close()
        time.sleep(0.1)
    raise RuntimeError(f"extensions did not settle (exit={child.poll()})")


def check_port_closed():
    with socket.socket() as test:
        test.settimeout(1)
        if test.connect_ex((HOST, PORT)) != errno.ECONNREFUSED:
            raise RuntimeError(f"test port {PORT} is not closed")


@contextlib.contextmanager
def isolated_home(*, separate=False):
    with tempfile.TemporaryDirectory(prefix="vis-golden-", dir="/tmp") as temp:
        home = Path(temp).resolve()
        db = home / "sessions.sqlite"
        token_path = home / "gateway.token"
        token = str(uuid.uuid4())
        fd = os.open(token_path, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o600)
        with os.fdopen(fd, "w") as f:
            f.write(token + "\n")
        for name in ("workspace", "tmp", "bin", "runtime", "logs", "push"):
            (home / name).mkdir()
        user, state = home, home
        if separate:
            state = home / ".vis"
            state.mkdir()
        env = {
            "HOME": str(user), "VIS_HOME": str(state), "VIS_DB_PATH": str(db),
            "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "TMPDIR": str(home / "tmp"),
            "VIS_NO_AUTO_INSTALL": "1", "VIS_INSTALL_DIR": str(home / "bin"),
            "VIS_RUNTIME_DIR": str(home / "runtime"),
        }
        yield home, token_path, env


def needs_session(plan):
    """Some pins open the session package before capturing a session ID."""
    return any(step.get("capture") and not step.get("capture_fallback")
               and step["request"].get("method") == "POST"
               and step["request"].get("path") == "/v1/sessions"
               for step in plan["steps"])
