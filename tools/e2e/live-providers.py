#!/usr/bin/env python3
"""Run native gateway turns through loopback fixtures or explicit test accounts."""
import argparse
import errno
from contextlib import contextmanager
import json
from importlib.metadata import distribution, version
import os
from pathlib import Path
import runpy
import shutil
from threading import Event
import signal
import socket
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.request

ROOT = Path(__file__).resolve().parents[2]
# Cargo output; bin/wt worktrees build elsewhere.
BUILD = ROOT / os.environ.get("CARGO_TARGET_DIR", "target")
sys.dont_write_bytecode = True
sys.path.insert(0, str(ROOT / "tools/testenv"))
from provider import HOLD, MODEL, QUEUED, TEXT, TOOL, provider

RUNTIME = "python"

STYLES = {
    "chat": "openai-compatible-chat",
    "responses": "openai-compatible-responses",
    "messages": "anthropic",
    "gemini": "gemini",
    "cloud-code": "cloud-code",
}


# This table uses the default dialect of each picker registration. The separate
# request fixtures also test the presets that accept a model-level dialect.
PRESETS = {
    "openai": "chat",
    "anthropic": "messages",
    "anthropic-coding-plan": "messages",
    "openai-codex": "responses",
    "github-copilot": "messages",
    "zai": "messages",
    "zai-coding-plan": "messages",
    "alibaba-coding-plan": "chat",
    "alibaba-token-plan": "chat",
    "openrouter": "chat",
    "ollama": "messages",
    "lmstudio": "messages",
    "antigravity": "cloud-code",
    "mistral": "chat",
    "opencode-go": "chat",
}
OAUTH = {"anthropic-coding-plan", "openai-codex", "github-copilot", "antigravity"}
LOCAL = {"ollama", "lmstudio"}
LIVE_KEYS = {
    "openai": "OPENAI_API_KEY",
    "anthropic": "ANTHROPIC_API_KEY",
    "github-copilot": "COPILOT_GITHUB_TOKEN",
    "zai": "ZAI_API_KEY",
    "zai-coding-plan": "ZAI_CODING_API_KEY",
    "alibaba-coding-plan": "ALIBABA_CODING_PLAN_API_KEY",
    "alibaba-token-plan": "ALIBABA_TOKEN_PLAN_API_KEY",
    "openrouter": "OPENROUTER_API_KEY",
    "mistral": "MISTRAL_API_KEY",
    "opencode-go": "OPENCODE_API_KEY",
}
LIVE_AUTH = {
    "anthropic-coding-plan": "anthropic-auth.json",
    "openai-codex": "openai-codex-auth.json",
    "antigravity": "antigravity-auth.json",
}


def unused_port():
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
        if port == 7890:
            raise RuntimeError("The test must not use the installed gateway port.")
        return port


class Gateway:
    def __init__(self, port, home):
        self.url = f"http://127.0.0.1:{port}"
        self.home = home

    def send(self, path, body=None, *, lease=None, method=None, timeout=5):
        headers = {"accept": "application/json", "accept-encoding": "identity"}
        token = (self.home / "gateway.token").read_text().strip()
        headers["authorization"] = f"Bearer {token}"
        if path.startswith("/v1/"):
            headers.update({
                "x-vis-client": "vis-tui",
                "x-vis-client-version": "0.9.2",
                "x-vis-protocol": "25",
                "x-vis-min-gateway-protocol": "25",
            })
        if lease is not None:
            headers["x-vis-client-id"] = lease
        data = None
        if body is not None:
            headers["content-type"] = "application/json"
            data = json.dumps(body).encode()
        req = urllib.request.Request(self.url + path, data=data, headers=headers, method=method)
        client = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        try:
            with client.open(req, timeout=timeout) as response:
                return json.load(response)
        except urllib.error.HTTPError as error:
            raise RuntimeError(f"{path}: HTTP {error.code} {error.read().decode()}") from error

    def await_value(self, path, pred, *, timeout=40):
        deadline = time.monotonic() + timeout
        last = None
        while time.monotonic() < deadline:
            try:
                last = self.send(path)
                if pred(last):
                    return last
            except (OSError, RuntimeError) as error:
                last = str(error)
            time.sleep(0.06)
        raise RuntimeError(f"{path} did not reach its expected state: {last}")


def staged_paths():
    """Use the offline test stage, not the user's installed packages."""
    stage = runpy.run_path(str(ROOT / "tools/testenv/stage.py"))
    packages, env = stage["staged_packages"](), stage["staged_runtime"]()
    return packages, Path(env["VIS_GATEWAY_RESOURCES"]) if env else None


def stage_probe_packages(packages, state):
    runtime_ids = set()
    for descriptor in sorted(packages.glob("*/*/vis-runtime.json")):
        package = descriptor.parent
        if "session" in json.loads(descriptor.read_text())["roles"]:
            runtime_ids.add(package.parent.name)
        destination = state / "runtimes" / package.parent.name / package.name
        if not destination.exists():
            shutil.copytree(package.resolve(), destination, symlinks=True)
    if RUNTIME in runtime_ids:
        return RUNTIME
    if len(runtime_ids) != 1:
        raise ValueError("Stage one session runtime for the provider probe.")
    return next(iter(runtime_ids))


def stage_text_fixture(state):
    """Install descriptor metadata only. A text probe must never spawn it."""
    fixtures = json.loads((ROOT / "contract/fixtures/runtime-package.json").read_text())
    manifest = fixtures["valid"]["Session role only"]["value"]
    manifest["descriptor_version"] = 3
    del manifest["protocol_version"]
    manifest["protocols"] = {"session": 2}
    manifest["session"]["state"] = {"format_id": "fixture", "format_version": 1}
    root = state / "runtimes" / manifest["id"] / manifest["version"]
    program = root / manifest["commands"]["session"][0]
    program.parent.mkdir(parents=True)
    program.write_text("Text probe: never execute this file.\n")
    (root / "vis-runtime.json").write_text(json.dumps(manifest))
    return manifest["id"]


def jailed(config):
    """These checks test the jail. The product default is off, so turn it on
    unless the config sets jail.enabled itself."""
    if config.strip() in ("", "{}"):
        return "jail:\n  enabled: true\n"
    lines = config.splitlines()
    if "jail:" not in (line.rstrip() for line in lines):
        return config.rstrip("\n") + "\njail:\n  enabled: true\n"
    start = [line.rstrip() for line in lines].index("jail:")
    block = []
    for line in lines[start + 1:]:
        if line and not line.startswith(" "):
            break
        block.append(line)
    if any(line.startswith("  enabled:") for line in block):
        return config
    lines.insert(start + 1, "  enabled: true")
    return "\n".join(lines) + "\n"


@contextmanager
def gateway(args, state, user, *, reuse=False, extra_env=None, private=False, auth=None):
    state.mkdir(mode=0o700, exist_ok=reuse)
    user.mkdir(mode=0o700, exist_ok=reuse)
    if auth is not None:
        name, data = auth
        with os.fdopen(os.open(state / name, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o600), "w") as f:
            json.dump(data, f)
    temp = state.parent / "tmp"
    temp.mkdir(exist_ok=reuse)
    (state / "config.yml").write_text(jailed(args.config))
    port = unused_port()
    env = {"HOME": str(user), "VIS_HOME": str(state), "TMPDIR": str(temp)}
    if os.name == "nt":
        env.update(SystemRoot=os.environ["SystemRoot"], USERPROFILE=str(user),
                   TEMP=str(temp), TMP=str(temp))
    else:
        env["PATH"] = "/usr/bin:/bin"
    if private:
        env["VIS_NO_AUTO_INSTALL"] = "1"
    runtime_id = RUNTIME
    installed = state / "runtimes"
    packages = getattr(args, "packages", None)
    resources = getattr(args, "resources", None)
    if getattr(args, "text_only", False) and packages is None and not installed.is_dir():
        runtime_id = stage_text_fixture(state)
        resources = resources or state.parent
    else:
        if packages is None and not installed.is_dir():
            packages, staged_resources = staged_paths()
            resources = resources or staged_resources
        if packages:
            runtime_id = stage_probe_packages(packages, state)
    if resources:
        env.update(VIS_GATEWAY_RESOURCES=str(resources), VIS_NO_AUTO_INSTALL="1")
    env.update(extra_env or {})
    with (state.parent / "gateway.log").open("w+", encoding="utf-8") as log:
        process = subprocess.Popen([
            str(args.binary), "gateway", "start", "--host", "127.0.0.1",
            "--port", str(port), "--require-token",
        ], cwd=state.parent, env=env, stdout=log, stderr=log)
        try:
            host = Gateway(port, state)
            host.await_value("/readyz", lambda value: value.get("pid") == process.pid)
            host.process = process
            host.runtime_id = runtime_id
            host.env = env
            yield host
        except BaseException:
            if not private:
                log.seek(0)
                print(log.read(), file=sys.stderr, end="")
            raise
        finally:
            if process.poll() is None:
                process.terminate()
            try:
                process.wait(timeout=8)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()


def check(host, project_dir, style, *, text_only=False, provider_id=None, rates=(5, 15)):
    # The Messages fixture's last usage record has no input count.
    input_tokens = 0 if style == "messages" else 30
    input_cost = input_tokens / 1_000_000 * rates[0]
    output_cost = 6 / 1_000_000 * rates[1]
    step_cost = input_cost + output_cost
    reply = "Script reply." if text_only and style == "chat" and host.runtime_id != RUNTIME else "Hello from the scripted provider."
    cases = [("text", TEXT, reply, 1)]
    if not text_only:
        cases.append(("tool", TOOL, "The result is 42.", 2))
    for key, prompt, final_text, iterations in cases:
        sid = host.send("/v1/sessions", {
            "channel": "tui", "root": str(project_dir), "runtime_id": host.runtime_id,
            "idempotency_key": f"tui:live-{key}",
        }, timeout=75)["id"]
        prefix = f"/v1/sessions/{sid}/turns"
        tid = host.send(prefix, {"request": prompt, "idempotency_key": key}, timeout=75)["turn_id"]
        path = f"{prefix}/{tid}"
        end = host.await_value(path, lambda v: v["status"] in {"completed", "failed", "cancelled", "suspended"})
        assert end["status"] == "completed" and final_text in json.dumps(end["content"]), end
        total_cost = end["cost"]["total_cost"]
        assert abs(end["cost"]["input_uncached_cost"] - input_cost * iterations) < 1e-12, end
        assert abs(end["cost"]["output_cost"] - output_cost * iterations) < 1e-12, end
        assert abs(total_cost - step_cost * iterations) < 1e-12, end
        assert end["cost"]["cache_read_cost"] == 0, end
        assert end["cost"]["cache_write_cost"] == 0, end
        actual = host.send(path + "?include=trace")["trace"]["iterations"]
        assert len(actual) == iterations, actual
        for step in actual:
            if provider_id is not None:
                assert step["provider"] == provider_id, step
            assert abs(step["cost_usd"] - step_cost) < 1e-12, step
            assert step["duration_ms"] >= 0, step
        assert abs(sum(step["cost_usd"] for step in actual) - total_cost) < 1e-12, actual
        usage = host.send(f"/v1/sessions/{sid}/usage")["usage"]
        if provider_id is not None:
            assert usage["input_tokens"] == input_tokens * iterations, usage
            assert usage["output_tokens"] == 6 * iterations, usage
        assert abs(usage["cost_usd"] - total_cost) < 1e-12, usage
        if key == "tool":
            assert "42" in json.dumps(actual), actual


def await_provider_hold(port):
    until = time.monotonic() + 10
    client = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    while time.monotonic() < until:
        with client.open(f"http://127.0.0.1:{port}/script/ready", timeout=3) as ready:
            if json.load(ready)["held"]:
                return
        time.sleep(0.1)
    raise RuntimeError("The provider did not start the held turn.")


def check_sdk_source(source):
    # tomllib needs 3.11; the release build container loads this file with 3.10.
    import tomllib

    import blockether.vis

    package = distribution("vis-agent")
    origin = json.loads(package.read_text("direct_url.json") or "{}")
    assert origin.get("url") == source.as_uri(), "Install the SDK from --sdk-source."
    installed = package.locate_file("blockether/vis/__init__.py").resolve()
    assert Path(blockether.vis.__file__).resolve() == installed
    with (source / "pyproject.toml").open("rb") as config:
        assert package.version == tomllib.load(config)["project"]["version"]


def sdk(host, project_dir, port, sdk_source=None):
    from blockether.vis import Client, Session

    if sdk_source is None:
        assert version("vis-agent") == "0.9.2"
    token = (host.home / "gateway.token").read_text().strip()
    with Client.gateway(host.url, token=token, timeout=12):
        session = Session.create(root=str(project_dir), runtime_id=RUNTIME, channel="sdk",
                                 provider="script", model=MODEL)
        for prompt, expected, steps in [
            (TEXT, "Hello from the scripted provider.", 1),
            (TOOL, "The result is 42.", 2),
        ]:
            turn = session.send(prompt)
            with session.events(reconnects=0, idle_timeout=12) as events:
                observed = []
                for event in events:
                    if event.turn_id != turn.id:
                        continue
                    observed.append(event)
                    if event.type in {"turn.completed", "turn.failed", "turn.cancelled"}:
                        break
            assert observed and observed[-1].type == "turn.completed", observed
            assert any(row.type == "content.block.delta" for row in observed), observed
            assert sum(row.type == "iteration.completed" for row in observed) == steps, observed
            landed = turn.read()
            assert landed["status"] == "completed" and expected in json.dumps(landed["content"]), landed
            listed = next(row for row in session.turns() if row["turn_id"] == turn.id)
            assert listed["status"] == "completed" and expected in json.dumps(listed["content"]), listed
        fork = session.fork(through_turn_id=turn.id)
        assert fork.id != session.id
        assert any("The result is 42." in json.dumps(row["content"]) for row in fork.turns())

        held = session.send(HOLD, idempotency_key="sdk-held")
        await_provider_hold(port)
        queued = session.send(QUEUED)
        assert queued.read()["status"] == "queued"
        assert [row["turn_id"] for row in session.turns(status="queued")] == [queued.id]
        assert session.cancel(idempotency_key="sdk-held")["status"] == "cancelling"
        with session.events(reconnects=0, idle_timeout=12) as events:
            assert any(row.type == "turn.cancelled" and row.turn_id == held.id
                       for row in events), held
        assert held.read()["status"] == "cancelled"


def tui(host, project_dir, launcher, explicit=False):
    import fcntl
    import pty
    import select
    import struct
    import termios

    if sys.platform != "darwin":
        raise RuntimeError("The TUI test needs the macOS guard for the installed daemon.")
    state = host.send("/v1/sessions", {
        "channel": "tui", "root": str(project_dir), "runtime_id": RUNTIME,
        "idempotency_key": "tui:live-pty", "provider": "script", "model": MODEL,
    })
    path = f"/v1/sessions/{state['id']}/turns"
    port = host.url.rsplit(":", 1)[-1]
    # Discovery may fall back to a managed start. Do not let it touch port 7890.
    profile = (f'(version 1)(allow default)(deny network-outbound)'
               f'(allow network-outbound (remote tcp "*:{port}"))'
               '(deny network-bind (local tcp "*:7890"))')
    env = {**host.env, "TERM": "xterm-256color", "LANG": "en_US.UTF-8"}
    if explicit:
        env.update(VIS_GATEWAY_URL=host.url,
                   VIS_GATEWAY_TOKEN=(host.home / "gateway.token").read_text().strip())
    leases = host.send("/v1/admin/status")["client_leases"]
    pid, fd = pty.fork()
    if pid == 0:
        try:
            os.chdir(project_dir)
            os.execve("/usr/bin/sandbox-exec", [
                "sandbox-exec", "-p", profile, str(launcher), "tui", "--session-id", state["id"],
            ], env)
        except OSError:
            os._exit(127)
    screen = bytearray()
    try:
        fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("4H", 34, 120, 0, 0))

        def read_screen():
            if select.select([fd], [], [], 0.1)[0]:
                try:
                    screen.extend(os.read(fd, 65536))
                except OSError as error:
                    if error.errno != errno.EIO:
                        raise
                    raise RuntimeError("The installed TUI closed its terminal.") from error

        deadline = time.monotonic() + 30
        while time.monotonic() < deadline:
            read_screen()
            if host.send("/v1/admin/status")["client_leases"] > leases and b"\x1b[" in screen:
                break
        else:
            raise RuntimeError("The launcher and TUI did not register through the isolated daemon.")
        cases = [
            (TEXT, b"Hello", "Hello from the scripted provider.", 1),
            (TOOL, b"42.", "The result is 42.", 2),
        ]
        for count, (prompt, visible, expected, steps) in enumerate(cases, start=1):
            screen.clear()
            os.write(fd, prompt.encode() + b"\r")
            deadline = time.monotonic() + 30
            while time.monotonic() < deadline:
                read_screen()
                turns = host.send(path)["turns"]
                # The TUI sends only changed cells. A full answer need not be contiguous.
                if (visible in screen and len(turns) == count
                        and turns[-1]["status"] == "completed"):
                    break
            else:
                raise RuntimeError(f"The terminal did not show {visible!r}; {len(turns)} turns saved.")
            assert expected in json.dumps(turns[-1]["content"]), turns[-1]
            trace = host.send(f"{path}/{turns[-1]['turn_id']}?include=trace")["trace"]["iterations"]
            assert len(trace) == steps, trace
    except BaseException:
        token = (host.home / "gateway.token").read_bytes().strip()
        print(repr(bytes(screen[-2048:]).replace(token, b"[token]")), file=sys.stderr)
        raise
    finally:
        os.close(fd)
        if not os.waitpid(pid, os.WNOHANG)[0]:
            try:
                os.killpg(pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            until = time.monotonic() + 3
            while time.monotonic() < until:
                if os.waitpid(pid, os.WNOHANG)[0]:
                    break
                time.sleep(0.05)
            else:
                os.killpg(pid, signal.SIGKILL)
                os.waitpid(pid, 0)


def restart(args, case, project_dir, port, resume):
    state, user = case / "state", case / "user"
    with gateway(args, state, user) as host:
        sid = host.send("/v1/sessions", {
            "channel": "tui", "root": str(project_dir), "runtime_id": RUNTIME,
            "idempotency_key": "tui:restart",
        })["id"]
        path = f"/v1/sessions/{sid}"
        held_request = {"request": HOLD, "idempotency_key": "held"}
        held = host.send(path + "/turns", held_request)
        await_provider_hold(port)
        later = host.send(path + "/turns", {"request": QUEUED, "idempotency_key": "later"})
        assert later["status"] == "queued", later
        if args.graceful:
            # Stop at once, while the session worker can still be starting.
            stopping = time.monotonic()
            host.process.terminate()
            assert host.process.wait(timeout=8) == 0
            took = time.monotonic() - stopping
            assert took < 1, f"the gateway took {took:.2f} s to stop"
        else:
            host.process.kill()
            assert host.process.wait(timeout=5) == -signal.SIGKILL
    resume.set()
    with gateway(args, state, user, reuse=True) as host:
        held_path = path + "/turns/" + held["turn_id"]
        past = host.await_value(held_path, lambda row: row["status"] == "completed")
        assert "The held request resumed." in json.dumps(past["content"]), past
        same = host.send(path + "/turns", held_request)
        assert same["turn_id"] == past["turn_id"] and same["status"] == "completed", same
        steps = host.send(held_path + "?include=trace")["trace"]["iterations"]
        assert len(steps) == 1, steps
        end = host.await_value(path + "/turns/" + later["turn_id"], lambda v: v["status"] == "completed")
        assert "The queued request ran." in json.dumps(end["content"]), end


def check_presets(args, ids):
    with tempfile.TemporaryDirectory(prefix="vg-presets-") as temp, provider() as port:
        for pid in ids:
            case = Path(temp) / pid
            project_dir = case / "project"
            project_dir.mkdir(parents=True)
            suffix = "" if PRESETS[pid] in {"responses", "cloud-code"} else "/v1"
            base = f"http://127.0.0.1:{port}{suffix}"
            # OAuth vendors use synthetic endpoint credentials, not a real sign-in.
            # Only OpenRouter supplies a price for this synthetic model.
            rates = (2, 8) if pid == "openrouter" else (5, 15)
            args.config = f"""providers:
  - id: {pid}
    base_url: {base}
    models:
      - name: {MODEL}
        is_tools_supported: true
"""
            if pid in OAUTH:
                key = "sk-ant-oat-fixture" if pid == "anthropic-coding-plan" else "loopback-fixture"
                args.config += f"    api_key: {key}\n"
            with gateway(args, case / "state", case / "user") as host:
                api = f"/v1/providers/{pid}"
                if pid not in OAUTH | LOCAL:
                    flow = host.send(api + "/auth/start", {})
                    assert flow["kind"] == "api-key", flow
                    result = host.send(api + "/auth/complete", {
                        "flow_id": flow["flow_id"], "api_key": "loopback-fixture",
                    })
                    assert result["status"] == "ok", result
                host.send(api + "/status")
                models = host.send("/v1/models")["models"]
                assert any(row["provider"] == pid and row["name"] == MODEL for row in models), models
                selected = host.send("/v1/router", {"provider": pid, "model": MODEL}, method="PATCH")
                assert (selected["default_provider"], selected["default_model"]) == (pid, MODEL), selected
                check(host, project_dir, PRESETS[pid], text_only=args.text_only,
                      provider_id=pid, rates=rates)
                tested = "text" if args.text_only else "text and jailed tool"
                print(f"{pid}: {tested}, tokens and cost passed", flush=True)


def acceptance_inputs(pid):
    prefix = "VIS_ACCEPT_" + pid.upper().replace("-", "_")
    model = prefix + "_MODEL"
    key = prefix + ("_AUTH_JSON" if pid in LIVE_AUTH else "_KEY")
    optional = "VIS_ACCEPT_ANTIGRAVITY_CLIENT_SECRET" if pid == "antigravity" else None
    return model, key if pid not in LOCAL else None, optional


def live_plan(ids):
    print("| Preset | Model variable | Credential variable | Optional variable | Calls | Cost class |")
    print("| --- | --- | --- | --- | --- | --- |")
    for pid in ids:
        model, key, optional = acceptance_inputs(pid)
        if pid in LOCAL:
            cost = "Local compute"
        elif pid in {"anthropic-coding-plan", "openai-codex", "github-copilot",
                    "zai-coding-plan", "alibaba-coding-plan", "antigravity", "opencode-go"}:
            cost = "Plan quota; possible overage"
        else:
            cost = "Token metered; model rate applies"
        calls = "Catalog lookup; one text turn; one tool turn with a follow-up"
        if pid == "github-copilot" or pid in LIVE_AUTH:
            calls += "; token exchange or refresh if needed"
        print(f"| {pid} | `{model}` | {f'`{key}`' if key else 'None'} | "
              f"{f'`{optional}`' if optional else 'None'} | {calls} | {cost} |")


def live_setup(pid, env):
    model_var, key_var, optional = acceptance_inputs(pid)
    credential = env.get(key_var, "").strip() if key_var else ""
    model = env.get(model_var, "").strip()
    if pid not in LOCAL and not credential:
        return f"set {key_var}", None
    if not model:
        return f"set {model_var} to a tool-capable model", None
    if len(model) > 256 or any(not c.isascii() or not (c.isalnum() or c in "-._:/@+") for c in model):
        return f"{model_var} is not a valid model ID", None
    child_env, auth = {}, None
    if pid in LIVE_AUTH:
        try:
            record = json.loads(credential)
        except (ValueError, RecursionError):
            return f"{key_var} must contain a credential object", None
        if not isinstance(record, dict):
            return f"{key_var} must contain a credential object", None
        auth = LIVE_AUTH[pid], record
        if optional and env.get(optional):
            child_env["VIS_ANTIGRAVITY_CLIENT_SECRET"] = env[optional]
    elif pid in LIVE_KEYS:
        child_env[LIVE_KEYS[pid]] = credential
    return None, (model, child_env, auth)


def live_turns(host, project_dir, pid, model, prompts):
    api = f"/v1/providers/{pid}"
    host.send(api + "/status")
    models = host.send("/v1/models")["models"]
    if not any(row["provider"] == pid and row["name"] == model for row in models):
        return "model not listed"
    selected = host.send("/v1/router", {"provider": pid, "model": model}, method="PATCH")
    if (selected["default_provider"], selected["default_model"]) != (pid, model):
        return "route not selected"
    for key, prompt, answer in prompts:
        sid = host.send("/v1/sessions", {
            "root": str(project_dir), "channel": "tui", "runtime_id": host.runtime_id,
        }, timeout=75)["id"]
        session = f"/v1/sessions/{sid}"
        tid = host.send(session + "/turns", {"request": prompt}, timeout=75)["turn_id"]
        path = session + "/turns/" + tid
        turn = host.await_value(path, lambda v: v["status"] in {"completed", "failed", "cancelled", "suspended"}, timeout=180)
        if turn["status"] != "completed" or answer.casefold() not in json.dumps(turn["content"]).casefold():
            return f"{key} turn did not complete as expected"
        steps = host.send(path + "?include=trace")["trace"]["iterations"]
        if len(steps) < (2 if key == "tool" else 1) or any(row["provider"] != pid for row in steps):
            return f"{key} turn did not use the expected route and steps"
        if key == "tool" and not any(
            form.get("tool_name") == "py3" and not form.get("error")
            for step in steps for form in step.get("forms", [])
        ):
            return "the tool turn did not record tool use"
        usage = host.send(session + "/usage")["usage"]
        # A Messages stream can end with an output-only usage record.
        if usage["input_tokens"] < 0 or usage["output_tokens"] <= 0:
            return f"{key} turn did not report usage"
        if not isinstance(turn["cost"], dict) or "total_cost" not in turn["cost"]:
            return f"{key} turn did not report cost"
    return None


def live_acceptance(args, ids):
    failures = 0
    print("| Preset | Result | Detail |", flush=True)
    print("| --- | --- | --- |", flush=True)
    for pid in ids:
        reason, setup = live_setup(pid, os.environ)
        if reason:
            print(f"| {pid} | skip | {reason} |", flush=True)
            continue
        model, child_env, auth = setup
        args.config = f"providers:\n  - id: {pid}\n    models:\n      - name: {json.dumps(model)}\n        is_tools_supported: true\n"
        prompts = (
            ("text", "Reply with the word ready. Do not call a tool.", "ready"),
            ("tool", "Use py3 to print the result of 19 times 23. Then give that result.", "437"),
        )
        try:
            with tempfile.TemporaryDirectory(prefix="vg-accept-") as temp:
                case = Path(temp)
                project_dir = case / "project"
                project_dir.mkdir()
                with gateway(args, case / "state", case / "user", extra_env=child_env,
                             private=True, auth=auth) as host:
                    failure = live_turns(host, project_dir, pid, model, prompts)
        except Exception:
            # Never render a provider exception, turn, log or trace with live credentials.
            failure = "gateway request or reply failed"
        if failure is None:
            print(f"| {pid} | pass | Text, tool, usage and cost |", flush=True)
        else:
            print(f"| {pid} | fail | {failure} |", flush=True)
            failures += 1
    return failures


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    binary = "vis.exe" if os.name == "nt" else "vis"
    parser.add_argument("--binary", type=Path, default=BUILD / "release" / binary)
    for name in ("resources", "packages"):
        parser.add_argument("--" + name, type=Path)
    parser.add_argument("--style", choices=STYLES, action="append")
    mode = parser.add_mutually_exclusive_group()
    parser.add_argument("--text-only", action="store_true", help="Test text without starting the session worker.")
    mode.add_argument("--presets", action="store_true", help="Test the 15 preset routes on loopback.")
    mode.add_argument("--preset", choices=PRESETS, help="Test one preset route on loopback.")
    mode.add_argument("--restart", action="store_true", help="Kill and restart a separate Chat gateway.")
    mode.add_argument("--graceful", action="store_true", help="Stop and restart while a provider is active.")
    mode.add_argument("--sdk", action="store_true", help="Run the installed vis SDK 0.9.2. Use its Python.")
    mode.add_argument("--sdk-source", type=Path, help="Run the installed SDK from bin/sdk-source.")
    mode.add_argument("--tui-launcher", type=Path, help="Run this installed vis-agent launcher in a PTY.")
    parser.add_argument("--tui-explicit", action="store_true", help="Use the TUI remote gateway setting.")
    acceptance = parser.add_mutually_exclusive_group()
    acceptance.add_argument("--live", action="store_true", help="Make billable calls with explicit VIS_ACCEPT_* credentials.")
    acceptance.add_argument("--plan", action="store_true", help="Show live calls and cost classes without reading credentials or calling a provider.")
    args = parser.parse_args()
    if args.plan:
        if args.text_only or args.style or args.tui_explicit or any((args.restart, args.graceful, args.sdk, args.sdk_source, args.tui_launcher)):
            parser.error("--plan only accepts preset selection")
        live_plan([args.preset] if args.preset else PRESETS)
        return 0
    if args.text_only and (args.restart or args.graceful or args.sdk or args.sdk_source or args.tui_launcher):
        parser.error("--text-only applies to the dialect and preset probes")
    if args.tui_explicit and not args.tui_launcher:
        parser.error("--tui-explicit needs --tui-launcher")
    if args.live:
        if args.text_only or args.style or any((args.restart, args.graceful, args.sdk, args.sdk_source, args.tui_launcher)):
            parser.error("--live runs both text and tool turns; only preset selection applies")
        ids = [args.preset] if args.preset else list(PRESETS)
        if all(live_setup(pid, os.environ)[0] is not None for pid in ids):
            return live_acceptance(args, ids)
    args.binary = args.binary.resolve(strict=True)
    staged_packages, staged_resources = staged_paths()
    for name, staged in (("packages", staged_packages), ("resources", staged_resources)):
        path = getattr(args, name) or staged
        if path is None:
            if args.text_only:
                continue
            parser.error(f"Set --{name} or run bin/test-env stage.")
        setattr(args, name, path.resolve(strict=True))
    if args.live:
        return live_acceptance(args, ids)
    if args.tui_launcher:
        args.tui_launcher = args.tui_launcher.resolve(strict=True)
    if args.sdk_source:
        args.sdk_source = args.sdk_source.resolve(strict=True)
        check_sdk_source(args.sdk_source)
    if args.presets or args.preset:
        if args.style:
            parser.error("--style does not apply to a preset probe")
        check_presets(args, [args.preset] if args.preset else PRESETS)
        return
    sdk_mode = args.sdk or args.sdk_source is not None
    styles = ["chat"] if args.restart or args.graceful or sdk_mode or args.tui_launcher else STYLES
    resume = Event()

    def resumed_reply(body):
        users = [msg for msg in body.get("messages", []) if msg.get("role") == "user"]
        if resume.is_set() and users and HOLD in json.dumps(users[-1]):
            return {"content": "The held request resumed."}, "stop"
        return None

    with tempfile.TemporaryDirectory(prefix="vg-live-") as temp, provider(chat=resumed_reply) as port:
        for name in args.style or styles:
            case = Path(temp) / name
            project_dir = case / "project"
            project_dir.mkdir(parents=True)
            # The placeholder credential only goes to the test server on loopback.
            args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}{'' if name == 'cloud-code' else '/v1'}
    api_style: {STYLES[name]}
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
        pricing:
          input: 5
          output: 15
    cloud_project: live-fixture
    """
            if args.restart or args.graceful:
                if name != "chat":
                    continue
                restart(args, case, project_dir.resolve(), port, resume)
                print("chat: native turn restart, receipt replay and queue resume passed", flush=True)
                continue
            with gateway(args, case / "state", case / "user") as host:
                if sdk_mode:
                    sdk(host, project_dir.resolve(), port, args.sdk_source)
                    print(f"{name}: SDK stream, tool, queue, cancel and fork passed", flush=True)
                elif args.tui_launcher:
                    tui(host, project_dir.resolve(), args.tui_launcher, args.tui_explicit)
                    mode = "explicit attach" if args.tui_explicit else "discovery"
                    print(f"{name}: installed TUI {mode}, text and jailed tool passed", flush=True)
                else:
                    check(host, project_dir.resolve(), name, text_only=args.text_only)
                    tested = "text" if args.text_only else "text and jailed tool"
                    print(f"{name}: {tested} passed", flush=True)


if __name__ == "__main__":
    sys.exit(main())
