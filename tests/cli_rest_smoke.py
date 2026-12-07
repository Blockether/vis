"""Check native history, launch and print against the loopback fixture only."""

import json
import os
import select
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.request
from pathlib import Path
from urllib.parse import parse_qs, urlsplit

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools/testenv"))
from provider import TEXT, provider

BIN = Path(sys.argv[1] if len(sys.argv) > 1 else "target/debug/vis-micro").resolve()


def run(home, provider_port):
    root = home / "smoke-project"
    root.mkdir()
    web = home / "bundle"
    web.mkdir()
    (web / "index.html").write_text("<!doctype html><title>Fixture</title>")
    env = {
        k: v
        for k, v in os.environ.items()
        if not k.startswith("VIS_") and k not in ("HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY")
    }
    env.update(
        HOME=str(home),
        VIS_HOME=str(home / "state"),
        VIS_DB_PATH=str(home / "db"),
        TMPDIR=str(home),
        VIS_WEB_DIR=str(web),
        VIS_GATEWAY_START_PORT="0",
        VIS_TEST_PROVIDER_PORT=str(provider_port),
    )

    def cli(*args, changes=None, check=True):
        return subprocess.run(
            [BIN, *args],
            env=env | (changes or {}),
            cwd=root,
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=30,
            check=check,
        )

    assert "Gateway: stopped" in cli("doctor").stdout
    assert "not installed" in cli("web", "--no-open", changes={"VIS_WEB_DIR": str(home / "missing")}, check=False).stderr
    assert not (home / "db").exists()
    with subprocess.Popen(
        [BIN, "gateway", "start", "--port", "0", "--host", "127.0.0.1", "--require-token"],
        env=env,
        cwd=root,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
    ) as gateway:
        try:
            assert select.select([gateway.stdout], [], [], 10)[0], "no listen line"
            url = gateway.stdout.readline().strip().split()[-1]
            assert urlsplit(url).hostname == "127.0.0.1"
            assert urlsplit(url).port not in (0, 7890, provider_port)
            opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
            token = (home / "state" / "gateway.token").read_text().strip()
            ready = urllib.request.Request(url + "/readyz", headers={"X-Vis-Protocol": "23", "Authorization": f"Bearer {token}"})
            for _ in range(120):
                try:
                    with opener.open(ready, timeout=1) as response:
                        assert response.status == 200
                    break
                except urllib.error.HTTPError as error:
                    if error.code != 503:
                        raise
                    time.sleep(.025)
                except urllib.error.URLError:
                    time.sleep(.025)
            else:
                raise AssertionError("gateway never became ready")

            assert "Gateway: running" in cli("doctor").stdout
            with opener.open(url + "/", timeout=1) as response:
                assert b"<title>Fixture</title>" in response.read()
            with opener.open(urllib.request.Request(url + "/", method="HEAD"), timeout=1) as response:
                assert response.read() == b""
                assert int(response.headers["content-length"]) > 0

            pair = cli("gateway", "pair", "--advertise", "https://phone.example.test/vis").stdout
            link = next(line for line in pair.splitlines() if line.startswith("vis://gateway?"))
            parsed = parse_qs(urlsplit(link).query)
            assert parsed.get("url") == ["https://phone.example.test/vis"]
            if not parsed.get("token"):
                raise AssertionError("pairing link omitted its credential")

            launch = cli("web", "--no-open").stdout.strip()
            fields = parse_qs(urlsplit(launch).fragment)
            if set(fields) != {"launch", "gw"}:
                raise AssertionError("web link did not contain a launch code and gateway id")
            redeem = urllib.request.Request(
                url + "/v1/web/launches/redeem",
                data=json.dumps({"code": fields["launch"][0]}).encode(),
                headers={"Content-Type": "application/json", "X-Vis-Protocol": "23"},
            )
            with opener.open(redeem, timeout=1) as response:
                grant = json.load(response)
                assert grant["gateway_id"] == fields["gw"][0] and grant["require_token"]
            try:
                opener.open(redeem, timeout=1).close()
            except urllib.error.HTTPError as error:
                assert error.code == 404
            else:
                raise AssertionError("web launch code was accepted twice")

            prompt = cli("-p", TEXT, "--persist", "--name", "CLI fixture", check=False)
            assert prompt.returncode == 0, prompt.stderr
            assert prompt.stdout == "Hello from the scripted provider.\n", repr(prompt.stdout)
            assert "CLI fixture" in cli("sessions", "list").stdout
            search = cli("sessions", "search", "scripted provider").stdout
            assert "1 match" in search and "reply" in search and "scripted provider" in search, search
            assert "smoke-project" in cli("projects", "list").stdout
        finally:
            gateway.terminate()
            try:
                gateway.wait(timeout=5)
            except subprocess.TimeoutExpired:
                gateway.kill()
                gateway.wait(timeout=5)


with tempfile.TemporaryDirectory(prefix="vg6-rest-cli-") as path, provider() as port:
    assert port != 7890
    run(Path(path), port)
print("CLI: doctor, missing and installed web, pairing, launch, print, and history passed")
