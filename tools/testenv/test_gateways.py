"""Run after tools/test-env stage and cargo build -p vis-gateway-server --features turn-fixture."""
import json
import os
import re
import shutil
import subprocess
import time
import unittest
from contextlib import contextmanager
from pathlib import Path

from harness import HOST, ROOT, isolated_home, stop
from provider import MODEL, TEXT, configure, provider
from stage import staged_packages, staged_runtime

VIS = ROOT / "target/debug/vis"


class Gateway:
    def __init__(self, home, env):
        self.child = None
        self.project = home / "project"
        self.env = env
        self.token = Path(env["VIS_HOME"]) / "gateway.token"

    def cli(self, *args, remote=None, check=True, cwd=None):
        env = self.env
        if remote is not None:
            env = dict(env, VIS_GATEWAY_URL=remote.address,
                       VIS_GATEWAY_TOKEN=self.token.read_text().strip())
        return subprocess.run([VIS, *args], env=env, cwd=cwd or self.project, stdin=subprocess.DEVNULL,
                              capture_output=True, text=True, timeout=40, check=check)

    def close(self):
        if self.child is not None:
            stop(self.child)
            self.child = None

    def start(self):
        self.child = subprocess.Popen(
            [VIS, "gateway", "start", "--host", HOST, "--port", "0", "--require-token"],
            env=dict(self.env, VIS_GATEWAY_OWNER_PID=str(os.getpid())), cwd=self.project,
            start_new_session=True, stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        deadline = time.monotonic() + 15
        while time.monotonic() < deadline and self.child.poll() is None:
            status = self.cli("gateway", "status", check=False)
            address = re.match(rf"gateway running pid={self.child.pid} url=(http://127[.]0[.]0[.]1:[0-9]+) ",
                               status.stdout)
            if status.returncode == 0 and address and "auth=token" in status.stdout:
                self.address = address[1]
                return
            time.sleep(0.1)
        raise RuntimeError(f"Gateway not ready (exit={self.child.poll()})")

    def prompt(self, message, *, session=None, cwd=None, provider="script"):
        result = self.cli("-p", "--json", "--persist", "--provider", provider, "--model", MODEL,
                          *(["--session-id", session] if session else []), message, remote=self, cwd=cwd)
        return json.loads(result.stdout)

    def export(self, sid, *, check=True):
        # A local export can start a replacement gateway and hide a failed restart.
        return self.cli("sessions", "export", sid, "--md", remote=self, check=check)

    def history(self):
        return self.cli("sessions", "list").stdout


@contextmanager
def gateway(*, scripted=True, jail=False, chat=None, cache_route=False):
    """Keep state and the scripted provider alive across gateway restarts."""
    packages = staged_packages()
    worker = staged_runtime()
    if packages is None or worker is None:
        raise RuntimeError("Run tools/test-env stage first")
    with isolated_home(separate=True) as (home, _, env), provider(council=True, chat=chat) as port:
        env.update(worker)
        state = Path(env["VIS_HOME"])
        shutil.copytree(packages, state / "runtimes")
        configure(home, port, state=state)
        if cache_route:
            # Only built-in presets support prefix reuse. Keep the route on loopback.
            with open(state / "config.yml", "a") as config:
                config.write(f"""  - id: mistral
    api_key: mock
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    models:
      - name: {MODEL}
        is_tools_supported: true
""")
        if jail:
            # Confined sessions get the descriptor channel that pass_fds uses.
            with open(state / "config.yml", "a") as config:
                config.write("\njail:\n  enabled: true\n")
        env.update(VIS_LOGIN_ENV="0")
        if scripted:
            env["VIS_TEST_PROVIDER_PORT"] = str(port)
        else:
            env.pop("VIS_TEST_PROVIDER_PORT", None)
        client = Gateway(home, env)
        try:
            client.start()
            yield client
        finally:
            client.close()


class GatewayTest(unittest.TestCase):
    def test_isolation_and_council_restart(self):
        with gateway() as a, gateway() as b:
            self.assertNotEqual(a.address, b.address)
            first = a.prompt(TEXT)
            self.assertEqual(first["status"], "completed")
            self.assertIn(first["session_id"], a.history())
            self.assertEqual(first["content"][-1]["markdown"], "Hello from the scripted provider.")
            self.assertIn("No sessions", b.history())
            for owner, other in ((a, b), (b, a)):
                owner.cli("gateway", "status", remote=owner)
                refused = other.cli("gateway", "status", remote=owner, check=False)
                self.assertNotEqual(refused.returncode, 0)
                self.assertIn("HTTP 401", refused.stderr)

            answer = "Both children finished. The first used copper."
            leader = b.prompt("Council fixture leader")
            self.assertEqual(leader["status"], "completed")
            sid = leader["session_id"]
            self.assertNotIn(sid, a.history())
            self.assertNotIn(first["session_id"], b.history())
            self.assertEqual(b.history().count(sid), 1)
            before = b.export(sid).stdout
            self.assertEqual(before.count(answer), 1)
            b.close()
            self.assertNotEqual(b.export(sid, check=False).returncode, 0)
            a.cli("gateway", "status", remote=a)
            b.start()
            b.cli("gateway", "status", remote=b)
            self.assertEqual(b.history().count(sid), 1)
            self.assertEqual(b.export(sid).stdout, before)


if __name__ == "__main__":
    unittest.main()
