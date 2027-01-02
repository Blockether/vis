#!/usr/bin/env python3
"""Run Identity E2E on an isolated Linux runner, never against a host gateway.

Build LOCAL Vis and its fixture with VIS_BUILD_IDENTITY_ROOT set to the canonical
WORK/fed/gateway path. Build REMOTE Vis for WORK/remote/installation/gateway.
Stage Companion and resources beside each binary. Prepare the SDK virtualenv in
the repository.
Requires pexpect, Spel on PATH, and an absolute CHROMIUM executable path.
Keep the work directory private; it contains browser profiles and screenshots.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import signal
import socket
import ssl
import stat
import subprocess
import sys
from collections.abc import Callable, Iterator
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager, redirect_stderr, suppress
from importlib import import_module
from mmap import ACCESS_READ, mmap
from pathlib import Path
from tempfile import TemporaryFile
from threading import Lock
from time import monotonic, sleep
from typing import TypedDict
from uuid import uuid4

import pexpect

REPO = Path(__file__).resolve().parents[4]
# Load the shared scripted adapter from the checkout, not the SDK package.
sys.path.insert(0, str(REPO / "tools/testenv"))
adapter = import_module("provider")
PROMPT = adapter.TOOL
TOOL = PROMPT.rstrip(".")
HOST = "127.0.0.1"
PORT = 7890
ADDRESS = f"{HOST}:{PORT}"
ORIGIN = f"http://{ADDRESS}"
IDENTITY = f"{ORIGIN}/#/identity"
REMOTE_PORT = 7891
REMOTE_ORIGIN = "https://localhost:8443"
REMOTE_IDENTITY = f"{REMOTE_ORIGIN}/#/identity"
NATIVE_OFFER = re.compile(
    rf"{re.escape(REMOTE_ORIGIN)} vis-remote:[0-9a-f]{{64}}:[0-9a-f]{{64}}:[0-9a-f]{{64}}"
)
REMOVE_OTHER_DEVICE = 'button[aria-label^="Remove device "]'
DEVICE_LINK = re.escape(IDENTITY) + r"\?device=[a-f0-9]{64}(?![a-f0-9])"
PASSPHRASE = "device recovery fixture passphrase"
REMOTE_PASSPHRASE = b"remote identity fixture passphrase"
OWNER_LINK = re.compile(
    re.escape(REMOTE_IDENTITY)
    + r"\?invite=vis%3A%2F%2Fowner%2F[a-f0-9]{64}%23[a-f0-9]{64}"
)
MEMBER = "Test Ada"
MEMBER_PROMPT = "Ada personal calculation."
OWNER_REPLY = "Verified the owner’s Python result: 42."
MEMBER_REPLY = "Verified the member’s Python result: 42."
COMPOSER = '[contenteditable="true"]'
MODEL_SWITCH = '[role="switch"][aria-label^="Allow gateway models"]'
FILES_BUTTON = '[aria-label="Files in Personal"]'
SHARING_ACTIONS = f'section[aria-label="{MEMBER}"] [aria-label="Actions for Personal"]'
DOWNLOAD_ROUTE = "/v1/identity/projects/files/download"
SEARCH_ROUTE = "/v1/identity/projects/files/search"


class Failure(Exception):
    """An error safe to print. Only pass scenario-authored messages."""


def require(condition: object, message: str) -> None:
    if not condition:
        raise Failure(message)


def wait_for(predicate: Callable[[], bool], message: str, timeout: float = 25) -> None:
    deadline = monotonic() + timeout
    while not predicate():
        remaining = deadline - monotonic()
        require(remaining > 0, message)
        sleep(min(0.25, remaining))


@contextmanager
def stage(name: str) -> Iterator[None]:
    try:
        yield
    except Failure as error:
        raise Failure(f"{name}: {error}") from None
    except pexpect.TIMEOUT:
        raise Failure(f"{name}: terminal prompt timed out") from None
    except pexpect.EOF:
        raise Failure(f"{name}: terminal exited before the expected prompt") from None
    except subprocess.TimeoutExpired:
        raise Failure(f"{name}: command timed out") from None
    except Exception as error:
        # Terminal and subprocess exceptions can contain messages, credentials or URLs.
        raise Failure(f"{name}: {type(error).__name__}") from None
    print(f"PASS: {name}", flush=True)


def check_port(port: int = PORT) -> None:
    # Never probe or reuse a listener already running on the gateway port.
    with socket.socket() as test:
        test.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        try:
            test.bind((HOST, port))
        except OSError:
            raise Failure("the isolated loopback port is not available") from None


def executable(path: Path, label: str) -> Path:
    path = path.resolve(strict=True)
    require(path.is_file() and os.access(path, os.X_OK), label)
    return path


def check_build_pin(binary: Path, root: Path) -> None:
    # Check before launching either artifact, not after the fixture writes its store.
    with binary.open("rb") as file, mmap(file.fileno(), 0, access=ACCESS_READ) as data:
        require(
            data.find(os.fsencode(root)) >= 0,
            "an executable was not built for its fixture identity root",
        )


def private_env(work: Path) -> dict[str, str]:
    # Do not inherit host Vis configuration, provider keys, proxies or browser state.
    env = {
        key: os.environ[key] for key in ("PATH", "LANG", "LC_ALL") if key in os.environ
    }
    for key in (
        "HOME",
        "TMPDIR",
        "XDG_CONFIG_HOME",
        "XDG_DATA_HOME",
        "XDG_CACHE_HOME",
        "XDG_RUNTIME_DIR",
        "XDG_STATE_HOME",
    ):
        path = work / key.lower()
        path.mkdir(mode=0o700)
        env[key] = str(path)
    env.update(VIS_LOGIN_ENV="0", PYTHONUNBUFFERED="1")
    return env


@contextmanager
def terminal(
    binary: Path, args: list[str], env: dict[str, str]
) -> Iterator[pexpect.spawn]:
    # pexpect owns its PTY and process group. Never enable terminal logging.
    child = pexpect.spawn(
        str(binary),
        args,
        cwd=str(REPO),
        env=env,
        encoding="utf-8",
        codec_errors="replace",
        timeout=60,
        echo=False,
    )
    child.delaybeforesend = None  # The prompts already guarantee readiness for input.
    try:
        yield child
    finally:
        try:
            # Include workers left in the PTY process group, even after EOF.
            if child.pid is not None and child.pid > 0:
                os.killpg(child.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        finally:
            child.close(force=True)


class Browser:
    def __init__(
        self,
        spel: Path,
        chromium: Path,
        work: Path,
        name: str,
        env: dict[str, str],
        *,
        origin: str = ORIGIN,
    ) -> None:
        self.origin = origin
        self.member = name == "member"
        self.env = env
        self.work = work
        self.args = [
            str(spel),
            "--session",
            f"{name}-{uuid4().hex[:8]}",
            "--executable-path",
            str(chromium),
            "--profile",
            str(work / name),
        ]
        self.active = False

    def run(self, *args: str, timeout: float = 35) -> str:
        result = subprocess.run(
            [*self.args, *args],
            cwd=REPO,
            env=self.env,
            capture_output=True,
            text=True,
            timeout=timeout,
            errors="replace",
        )
        require(result.returncode == 0, f"Spel {args[0]} failed")
        return result.stdout.strip()

    @contextmanager
    def session(self) -> Iterator[None]:
        try:
            yield
        finally:
            if self.active:
                failed = sys.exc_info()[0] is not None
                self.active = False
                try:
                    self.run("close", timeout=12)
                except Exception:
                    # Nothing printed by Spel, including errors, belongs in CI logs.
                    if not failed:
                        raise Failure(
                            "could not close the isolated Spel session"
                        ) from None

    def open(self, url: str) -> None:
        require(
            url.startswith(f"{self.origin}/#/"),
            "browser destination is not the fixture gateway",
        )
        self.active = True
        self.run("open", url)

    def button(self, name: str) -> None:
        self.run("find", "role", "button", "click", "--name", name)

    def text_click(self, text: str) -> None:
        self.run("find", "text", text, "click")

    def evaluate(self, code: str) -> str:
        return self.run("eval-js", code)

    def body(self) -> str:
        return self.run("get", "text", "body")

    def see(self, text: str, *, timeout: float = 25) -> None:
        wait_for(lambda: text in self.body(), f"missing {text}", timeout)

    def selector(self, selector: str) -> bool:
        return (
            self.evaluate(f"Boolean(document.querySelector({json.dumps(selector)}))")
            == "true"
        )

    def checked(self, checked: bool) -> None:
        expected = json.dumps("true" if checked else "false")
        expr = f"document.querySelector({json.dumps(MODEL_SWITCH)})?.ariaChecked === {expected}"
        wait_for(lambda: self.evaluate(expr) == "true", "unexpected model permission")

    def copy(self, label: str) -> str:
        self.evaluate(
            "navigator.clipboard.writeText = async s => { window.identityE2eCopy = s }; true"
        )
        try:
            self.button(label)
            copied = self.evaluate("window.identityE2eCopy ?? ''")
            return json.loads(copied) if copied.startswith('"') else copied
        finally:
            self.evaluate(
                "delete navigator.clipboard.writeText; delete window.identityE2eCopy; true"
            )

    def screenshot(self, name: str) -> None:
        self.run("screenshot", str(self.work / name))

    def no_http_failures(self) -> None:
        # The member cannot enumerate the owner's people directory.
        exception = (
            " && !(e.responseStatus === 403 && new URL(e.name).pathname === '/v1/identity/people')"
            if self.member
            else ""
        )
        has_errors = self.evaluate(
            f"performance.getEntriesByType('resource').some(e => e.responseStatus >= 400{exception})"
        )
        require(has_errors == "false", "browser observed an unexpected HTTP error")


class ChatMessage(TypedDict, total=False):
    role: str
    content: str
    tool_call_id: str


class ToolSchema(TypedDict, total=False):
    properties: dict[str, object]


class ChatFunction(TypedDict, total=False):
    name: str
    parameters: ToolSchema


class ChatTool(TypedDict, total=False):
    function: ChatFunction


class ChatRequest(TypedDict, total=False):
    messages: list[ChatMessage]
    tools: list[ChatTool]


class PythonProbe:
    """Accept only the CPython result from this turn's own tool invocation."""

    def __init__(self, agent_path: Path) -> None:
        self.agent_path = str(agent_path)
        self.lock = Lock()
        self.prompt = ""
        self.reply = ""
        self.call_id = ""
        self.called = self.verified = self.failed = False

    def start(self, prompt: str, reply: str) -> None:
        with self.lock:
            self.prompt, self.reply = prompt, reply
            self.call_id = f"identity-python-{uuid4().hex}"
            self.called = self.verified = self.failed = False

    def __call__(self, body: ChatRequest) -> tuple[dict[str, object], str]:
        with self.lock:
            try:
                return self.respond(body)
            except Exception:
                self.failed = True
                return {"content": "Python proof failed."}, "stop"

    def respond(self, body: ChatRequest) -> tuple[dict[str, object], str]:
        # OpenAI-compatible provider input is foreign JSON, not Vis wire JSON.
        messages = body.get("messages", [])
        if not self.prompt or not any(
            self.prompt in json.dumps(message.get("content", ""))
            for message in messages
            if message.get("role") == "user"
        ):
            return {"content": "Identity test provider."}, "stop"

        require(not self.failed, "the Python proof already failed")
        tail = next(
            (
                message
                for message in reversed(messages)
                if message.get("role") == "tool"
            ),
            {},
        )
        if tail:
            proof = f"{self.call_id}:cpython:42"
            require(
                self.called
                and tail.get("tool_call_id") == self.call_id
                and proof in tail.get("content", ""),
                "invalid Python tool result",
            )
            self.verified = True
            return {"content": self.reply}, "stop"

        offered = [item.get("function", {}) for item in body.get("tools", [])]
        require(
            not self.called
            and any(
                tool.get("name") == "py3"
                and "code" in tool.get("parameters", {}).get("properties", {})
                for tool in offered
            ),
            "the provider was not offered the expected Python tool",
        )
        self.called = True
        code = f"""import os, shutil, sys
if shutil.which("vis") or os.path.exists({self.agent_path!r}):
    raise RuntimeError("operator resources visible to worker")
try:
    from blockether.vis import Client, errors
except ModuleNotFoundError as missing:
    if missing.name not in ("blockether", "blockether.vis"):
        raise
else:
    try:
        Client.operator()
    except (errors.PermissionDenied, errors.TransportError):
        pass
    else:
        raise RuntimeError("worker received operator grant")
print({self.call_id!r} + ":" + sys.implementation.name + ":" + str(6 * 7))
"""
        return {
            "tool_calls": [
                {
                    "index": 0,
                    "id": self.call_id,
                    "type": "function",
                    "function": {
                        "name": "py3",
                        "arguments": json.dumps({"code": code}),
                    },
                }
            ]
        }, "tool_calls"

    def done(self) -> None:
        with self.lock:
            require(
                self.verified and not self.failed,
                "CPython result was not verified by the provider",
            )
            self.prompt = ""


def cli_error(result: subprocess.CompletedProcess[str]) -> str:
    categories = re.findall(
        r"\b(?:[45][0-9]{2}|verified|connect|unauthorized|forbidden|permission|denied|invalid|busy|locked|refused|timeout|identity|unavailable|login|access|closed|reset|authentication|failed|response|unexpected|end|error|json|missing|session|expired|os error \d+|connection|broken|pipe|peer|gateway|answer|http|refused|message|incomplete|before|sending|canceled|pending|file|such|permission|resource|temporarily|open|socket|process|local|grant|verified|protocol|read|closed|timed|out|address|already|bound|use|denied|transport|channel|network|aborted|early|received|client|server|eof|socket|device|not|found|too|many|files|interrupted|reset|access|operation|permitted|by|system)\b",
        result.stderr.lower(),
    )
    return " ".join(categories[:10])


class Installation:
    def __init__(self, vis: Path, base: Path, env: dict[str, str]) -> None:
        self.vis = vis
        self.base = base
        self.home = base / "home"
        self.cli_socket = base / "gateway" / "cli.sock"
        self.env = env

    def cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.vis), *args],
            cwd=REPO,
            env=self.env,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            errors="replace",
            timeout=12,
        )

    def status(self) -> bool:
        result = self.cli("gateway", "status")
        require(
            result.returncode == 0,
            f"LOCAL status exited {result.returncode}: {cli_error(result)}",
        )
        return "local-identity" in result.stdout

    def cli_lists(self) -> None:
        for area, expected in (("projects", "Personal"), ("sessions", TOOL)):
            result = self.cli(area, "list")
            require(
                result.returncode == 0,
                f"LOCAL CLI {area} list exited {result.returncode}: {cli_error(result)}",
            )
            require(
                expected in result.stdout,
                f"LOCAL CLI {area} list missing expected entry",
            )

    @contextmanager
    def boot(self, *, pairing: bool = False) -> Iterator[tuple[pexpect.spawn, str]]:
        check_port()
        require(not self.cli_socket.exists(), "LOCAL CLI socket is already present")
        mode = ["pair"] if pairing else ["start", "--identity=local"]
        args = [
            "gateway",
            *mode,
            "--db",
            str(self.home / "store"),
        ]
        with terminal(
            self.vis, args, dict(self.env, VIS_HOME=str(self.home))
        ) as gateway:
            gateway.expect_exact("Unlock Vis identity: ")
            gateway.sendline(PASSPHRASE)
            if pairing:
                gateway.expect(DEVICE_LINK)
                link = gateway.after
                if not isinstance(link, str):
                    raise Failure("missing pairing link")
            else:
                gateway.expect_exact(f"listening on {ORIGIN}")
                link = IDENTITY
            wait_for(
                lambda: self.cli_socket.is_socket(), "LOCAL CLI socket did not appear"
            )
            yield gateway, link
            require(gateway.isalive(), "gateway exited before shutdown")
            gateway.kill(signal.SIGTERM)
            gateway.expect(pexpect.EOF, timeout=20)
            gateway.close()
            require(gateway.exitstatus == 0, "gateway did not stop cleanly")
        require(
            not self.cli_socket.exists(), "gateway left its LOCAL CLI socket behind"
        )
        result = self.cli("gateway", "status")
        require(result.returncode > 0, "LOCAL CLI did not refuse access while offline")
        check_port()


def verify_sdk_and_cli(fixture: pexpect.spawn, installation: Installation) -> None:
    with ThreadPoolExecutor(max_workers=3) as pool:
        results = [pool.submit(installation.status) for _ in range(3)]
        require(
            all(result.result() for result in results),
            "concurrent LOCAL CLI authentication failed",
        )
    fixture.sendline(ADDRESS)
    try:
        fixture.expect_exact("SDK_OK")
    except pexpect.EOF:
        # Report only source locations, never the fixture output or bearer.
        sites = re.findall(r"[a-z_]+\.rs:\d+:\d+", fixture.before or "")
        site = sites[-1] if sites else "unknown location"
        raise Failure(f"SDK fixture exited during authentication ({site})") from None


def new_personal_session(browser: Browser) -> None:
    browser.run("press", "Escape")

    def new_session() -> bool:
        match = re.search(
            r'New session in Personal" \[(@\w+)\]', browser.run("snapshot", "-i")
        )
        if not match:
            return False
        browser.run("click", match[1])
        return True

    wait_for(new_session, "missing Personal session action")
    wait_for(lambda: browser.selector(COMPOSER), "new session composer did not appear")


def start_personal_turn(
    browser: Browser, probe: PythonProbe, prompt: str, reply: str
) -> None:
    new_personal_session(browser)
    probe.start(prompt, reply)
    browser.run("click", COMPOSER)
    browser.run("type", COMPOSER, prompt)
    browser.run("press", "Enter")
    browser.see(reply, timeout=90)
    probe.done()


def enroll_member(owner: Browser, member: Browser) -> None:
    owner.open(IDENTITY)
    owner.see("Invite person")
    owner.button("Invite person")
    owner.see("Back to People")
    owner.button("Invite person")
    invitation = owner.copy("Copy invitation link")
    member.open(invitation)
    member.see("Invited by")
    member.run("fill", "input[data-slot=input]", MEMBER)
    member.run("click", "[role=checkbox]")
    member.button("Join")
    code = member.copy("Copy return code")
    require(code.startswith("vis://applicant#"), "invalid enrollment return code")
    owner.run("fill", '[aria-label="Return code"]', code)
    owner.button("Check code")
    owner.see(MEMBER)
    owner.button("Approve")
    owner.see("Member added")
    member.button("Close")
    member.see("Open sessions")
    require(TOOL not in member.body(), "member could see private owner history")
    owner.button("Back to People")
    owner.see(MEMBER)


def refresh_grant(member: Browser, visible: Callable[[], bool], message: str) -> None:
    # MemberHome takes a snapshot, not a subscription. Refresh only completed
    # snapshots, never repeat a mutation or hide an HTTP error.
    for _ in range(3):
        member.button("Refresh")
        member.see("Open sessions")
        member.no_http_failures()
        if visible():
            return
        sleep(0.5)
    raise Failure(message)


def grant_access(owner: Browser, member: Browser) -> None:
    owner.checked(False)
    owner.run("click", MODEL_SWITCH)
    owner.checked(True)
    owner.run("click", SHARING_ACTIONS)
    owner.text_click("Manage sharing")
    owner.button(f"Share read-only with {MEMBER}")
    owner.see(f"Shared read-only with {MEMBER}")
    refresh_grant(member, lambda: TOOL in member.body(), "missing shared session")
    member.text_click(TOOL)
    member.see(OWNER_REPLY)
    require(
        "Read-only" in member.body() and not member.selector(COMPOSER),
        "shared history was not read-only",
    )
    require(
        not member.selector(FILES_BUTTON), "read-only history exposed project files"
    )


def grant_files(owner: Browser, member: Browser) -> None:
    owner.button("Share files…")
    owner.button(f"Share files with {MEMBER}")
    owner.see("File access granted until restart")
    owner.see("Stop sharing files")
    refresh_grant(
        member,
        lambda: member.selector(FILES_BUTTON),
        "member did not receive file access",
    )


def check_file_access(
    owner: Browser, member: Browser, installation: Installation
) -> None:
    filename = "identity-e2e-sample.txt"
    marker = f"file-proof-{uuid4().hex}"
    sample = installation.base / "projects" / "Personal" / filename
    sample.write_text(marker, encoding="utf-8")
    grant_files(owner, member)
    member.button("Files in Personal")
    member.run("fill", '[aria-label="Find files"]', filename)
    member.run("press", "Enter")
    member.button(filename)
    member.see(marker)
    destination = member.work / "downloaded-proof.txt"
    member.run(
        "download",
        'section[aria-label="File"] button',
        str(destination),
        "--timeout",
        "6000",
    )
    require(
        destination.read_bytes() == marker.encode(), "downloaded bytes did not match"
    )
    destination.unlink()
    member.no_http_failures()

    owner.button("Stop sharing files")
    owner.see("File access stopped")
    sample.write_text("withdrawn", encoding="utf-8")
    member.evaluate("performance.clearResourceTimings(); true")
    member.button("Save")
    member.see("File access denied")
    require(
        marker not in member.body(), "the stale panel retained the private file preview"
    )
    denied = member.evaluate(
        "(()=>{const errors = performance.getEntriesByType('resource').filter(e => e.responseStatus >= 400);"
        "return errors.length > 0 && errors.every((e, i) => e.responseStatus === 403 && "
        f"new URL(e.name).pathname === (i === 0 ? {json.dumps(DOWNLOAD_ROUTE)} : {json.dumps(SEARCH_ROUTE)}))"
        "})()"
    )
    require(denied == "true", "stale download was not refused with HTTP 403")
    member.evaluate("performance.clearResourceTimings(); true")
    # Wait for the shared project to reload, not just for its old button to vanish.
    refresh_grant(
        member,
        lambda: TOOL in member.body() and not member.selector(FILES_BUTTON),
        "file grant still visible",
    )
    require(
        marker not in member.body(),
        "refresh did not remove the withdrawn file access",
    )


def withdraw_access(owner: Browser, member: Browser) -> None:
    owner.checked(True)
    owner.run("click", MODEL_SWITCH)
    owner.checked(False)
    owner.run("click", SHARING_ACTIONS)
    owner.text_click(f"Stop sharing with {MEMBER}")
    owner.button("Confirm stop sharing")
    owner.see(f"Stopped sharing with {MEMBER}")
    member.button("Refresh")
    wait_for(
        lambda: "Open sessions" in member.body() and TOOL not in member.body(),
        "history not withdrawn",
    )
    require(
        TOOL not in member.body() and OWNER_REPLY not in member.body(),
        "member could still see the withdrawn project",
    )
    owner.button("Refresh")
    owner.see(MEMBER)
    owner.checked(False)


def scenario(
    installation: Installation,
    fixture: pexpect.spawn,
    owner: Browser,
    member: Browser,
    probe: PythonProbe,
    restarts: int,
) -> None:
    with (
        installation.boot(pairing=True) as (gateway, link),
        owner.session(),
        member.session(),
    ):
        with stage("Pair the owner in Companion Web"):
            owner.open(link)
            owner.button("Add this device")
            owner.see("six digits")
            number = owner.run("get", "text", "output[aria-label=Number]")
            require(
                re.fullmatch(r"[0-9]{6}", number), "invalid browser confirmation code"
            )
            gateway.expect_exact("code shown in Companion Web (input hidden): ")
            gateway.sendline(number)
            owner.see("Personal")
            require(
                "My profile" in owner.body(),
                "owner profile not available after pairing",
            )
        with stage(
            "Authenticate CLI and SDK over HTTP and verify SDK rotation over HTTPS"
        ):
            verify_sdk_and_cli(fixture, installation)
        with stage("Grant operator SDK access but deny it to jailed CPython"):
            grant_sdk(installation)
            start_personal_turn(owner, probe, PROMPT, OWNER_REPLY)
            owner.screenshot("owner-turn.png")
            owner.no_http_failures()
            installation.cli_lists()
        with stage("Invite and pair a member without exposing private history"):
            enroll_member(owner, member)
        with stage("Grant model selection and read-only history"):
            grant_access(owner, member)
        with stage("Preview and download a file, then refuse a stale download"):
            check_file_access(owner, member, installation)
        with stage("Run the member's independent model turn with CPython"):
            member.button("Open sessions")
            start_personal_turn(member, probe, MEMBER_PROMPT, MEMBER_REPLY)
            member.screenshot("member-turn.png")
        with stage("Grant file access again to test expiry across restart"):
            # Start a new document in the paired profile, not a fragment navigation
            # competing with the session router after the member turn.
            member.no_http_failures()
            member.run("open", "about:blank")
            member.open(IDENTITY)
            member.see("Open sessions")
            member.no_http_failures()
            member.see(TOOL)
            grant_files(owner, member)

    for _ in range(restarts):
        with (
            stage("Stress a restart and confirm LOCAL CLI shutdown"),
            installation.boot(),
        ):
            verify_sdk_and_cli(fixture, installation)
            installation.cli_lists()

    with installation.boot() as (_, url), owner.session(), member.session():
        with stage("Authenticate CLI and SDK on the second boot"):
            verify_sdk_and_cli(fixture, installation)
        with stage("Restore the owner session and verify its saved transcript"):
            owner.open(url)
            owner.see("Personal")
            owner.run("press", "Escape")
            if OWNER_REPLY not in owner.body():
                owner.text_click(TOOL)
            owner.see(OWNER_REPLY)
            owner.screenshot("owner-restored.png")
            owner.no_http_failures()
            installation.cli_lists()
        with stage("Restore member login and history but not expiring file access"):
            member.open(url)
            member.see(TOOL)
            require(
                not member.selector(FILES_BUTTON),
                "file access survived a gateway restart",
            )
            member.text_click(TOOL)
            member.see(OWNER_REPLY)
        with stage("Revoke persisted model and project access"):
            owner.open(IDENTITY)
            owner.see(MEMBER)
            withdraw_access(owner, member)
            owner.no_http_failures()
        with stage("Sign out across owner tabs without unpairing or ending CLI access"):
            owner.see("Sign out of Vis")
            owner.run("tab", "new", IDENTITY)
            owner.see("Sign out of Vis")
            owner.button("Sign out of Vis")
            owner.see("Signed out on this browser.")
            owner.run("tab", "0")
            owner.see("Signed out on this browser.")
            owner.run("reload")
            owner.see("Signed out on this browser.")
            require(installation.status(), "browser logout ended CLI access")
            owner.button("Sign in")
            owner.see("Sign out of Vis")
            owner.see(MEMBER)


class RemoteCli:
    def __init__(self, local: Installation) -> None:
        self.local = local

    def cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return self.local.cli("--gateway", "office", *args)

    def reject_endpoint(self, alias: str, origin: str) -> None:
        offer = "vis-remote:" + ":".join(token * 64 for token in "123")
        self.reject_offer(alias, f"{origin} {offer}")

    def reject_offer(self, alias: str, line: str) -> None:
        with terminal(
            self.local.vis, ["--gateway", alias, "gateway", "pair"], self.local.env
        ) as child:
            child.expect_exact("Paste REMOTE invitation (input hidden): ")
            child.sendline(line)
            child.expect(pexpect.EOF)
            child.close()
            require(child.exitstatus not in (0, None), "invalid TLS pairing succeeded")

    def pair(self, offer: str) -> str:
        require(NATIVE_OFFER.fullmatch(offer), "invalid REMOTE Native CLI offer")
        with terminal(
            self.local.vis, ["--gateway", "office", "gateway", "pair"], self.local.env
        ) as child:
            child.expect_exact("Paste REMOTE invitation (input hidden): ")
            child.sendline(offer)
            child.expect(r"Comparison code: ([0-9]{6})(?![0-9])")
            match = child.match
            if not isinstance(match, re.Match):
                raise Failure("missing REMOTE comparison code")
            code = match[1]
            child.expect(pexpect.EOF)
            child.close()
            require(child.exitstatus == 0, "REMOTE CLI did not submit enrollment")
        return code

    def status(self) -> None:
        result = self.cli("gateway", "status")
        require(
            result.returncode == 0
            and "gateway running" in result.stdout
            and "auth=remote-identity" in result.stdout,
            "REMOTE CLI status did not authenticate the selected gateway",
        )

    def refused(self, message: str, action: str = "status") -> None:
        result = self.cli("gateway", action)
        require(result.returncode > 0, message)

    def lists(self) -> None:
        projects = self.cli("projects", "list")
        require(
            projects.returncode == 0,
            f"REMOTE CLI projects list exited {projects.returncode}",
        )
        require(
            "Personal" in projects.stdout,
            "REMOTE CLI could not list the owner's projects",
        )
        sessions = self.cli("sessions", "list")
        require(
            sessions.returncode == 0 and "No sessions found." in sessions.stdout,
            "REMOTE CLI sessions did not come from the fresh REMOTE store",
        )

    def login(self) -> None:
        result = self.cli("gateway", "login")
        require(
            result.returncode == 0 and "Signed in to REMOTE." in result.stdout,
            "REMOTE CLI login failed",
        )
        self.status()

    def logout(self) -> None:
        result = self.cli("gateway", "logout")
        require(
            result.returncode == 0 and "Signed out of REMOTE." in result.stdout,
            "REMOTE CLI logout failed",
        )
        self.refused("REMOTE CLI automatically signed back in after logout")
        require(
            self.cli("projects", "list").returncode > 0,
            "REMOTE project access survived CLI logout",
        )
        require(self.local.status(), "REMOTE CLI logout ended LOCAL CLI access")

    def check_routing(self) -> None:
        unknown = self.local.cli("--gateway", "unknown", "gateway", "status")
        require(unknown.returncode > 0, "unknown CLI alias fell back to LOCAL")
        require(self.local.status(), "unqualified status did not select LOCAL")
        self.local.cli_lists()
        self.lists()


class RemoteGrant(TypedDict):
    owner_projects: str
    home: str
    installation: str
    group: str
    allow_first_use: bool
    mode: str


def invite_remote_owner(vis: Path, base: Path, env: dict[str, str]) -> str:
    root = base / "gateway"
    base.mkdir(mode=0o700)
    root.mkdir(mode=0o700)
    home = base / "home"
    home.mkdir(mode=0o700)
    projects = base / "projects"
    projects.mkdir(mode=0o700)
    grant: RemoteGrant = {
        "owner_projects": str(projects),
        "home": str(home),
        "installation": "identity-e2e-remote",
        "group": "passphrase",
        "allow_first_use": True,
        "mode": "remote",
    }
    # The runner has umask 077. No keys or claimed state are preseeded.
    with (root / "host.json").open("x", encoding="utf-8") as file:
        json.dump(grant, file)
    issued = subprocess.run(
        [str(vis), "identity", "invite-owner", "--key-store=passphrase"],
        cwd=REPO,
        # Only the offline invitation needs the advertised origin.
        env=dict(env, VIS_GATEWAY_ADVERTISE=REMOTE_ORIGIN),
        input=REMOTE_PASSPHRASE,
        capture_output=True,
        timeout=30,
    )
    require(issued.returncode == 0, "REMOTE owner invitation failed")
    links = [
        line
        for line in issued.stdout.decode().splitlines()
        if OWNER_LINK.fullmatch(line)
    ]
    require(len(links) == 1, "missing REMOTE owner invitation for the fixture origin")
    return links[0]


def no_remote_agent(base: Path) -> None:
    require(
        not os.path.lexists(base / "gateway" / "cli.sock"),
        "REMOTE exposed a LOCAL CLI agent socket",
    )


@contextmanager
def boot_remote(vis: Path, base: Path, env: dict[str, str]) -> Iterator[None]:
    check_port(REMOTE_PORT)
    no_remote_agent(base)
    # REMOTE accepts exact bytes through a pipe, with EOF and no newline. Do not
    # use a PTY or let the subprocess print unsanitized output into the CI log.
    with TemporaryFile(dir=base) as output:
        gateway = subprocess.Popen(
            [
                str(vis),
                "gateway",
                "start",
                "--identity=remote",
                "--key-store=passphrase",
                "--host",
                HOST,
                "--port",
                str(REMOTE_PORT),
                "--advertise",
                REMOTE_ORIGIN,
                "--db",
                str(base / "home" / "store"),
            ],
            cwd=REPO,
            env=env,
            stdin=subprocess.PIPE,
            stdout=output,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
        )
        try:
            assert gateway.stdin is not None
            with gateway.stdin as pipe:
                pipe.write(REMOTE_PASSPHRASE)
            banner = f"vis-agent gateway (VIS-FED development) listening on {REMOTE_ORIGIN}\n"

            def ready() -> bool:
                require(
                    gateway.poll() is None, "REMOTE gateway exited before readiness"
                )
                # pread does not move the child's write offset.
                return banner.encode() in os.pread(output.fileno(), 65536, 0)

            wait_for(ready, "REMOTE gateway did not become ready", timeout=60)
            no_remote_agent(base)
            yield
            require(gateway.poll() is None, "REMOTE gateway exited before shutdown")
            gateway.terminate()
            require(
                gateway.wait(timeout=20) == 0, "REMOTE gateway did not stop cleanly"
            )
        finally:
            with suppress(ProcessLookupError):
                os.killpg(gateway.pid, signal.SIGKILL)
            gateway.wait(timeout=10)
    no_remote_agent(base)
    check_port(REMOTE_PORT)


def remote_scenario(vis: Path, base: Path, owner: Browser, env: dict[str, str]) -> None:
    with stage("Issue a REMOTE owner invitation offline"):
        link = invite_remote_owner(vis, base, env)
    with stage("Claim REMOTE in Companion without starting a CLI agent"):
        with boot_remote(vis, base, env), owner.session():
            owner.open(link)
            owner.see("Owner link or invitation")
            owner.button("Continue")
            owner.see("Invite person")
            owner.see("Sign out of Vis")
            no_remote_agent(base)
    with stage("Restore REMOTE after restart, sign out, and sign in again"):
        with boot_remote(vis, base, env), owner.session():
            owner.open(REMOTE_IDENTITY)
            owner.see("Invite person")
            owner.button("Sign out of Vis")
            owner.see("Signed out on this browser.")
            owner.run("reload")
            owner.see("Signed out on this browser.")
            owner.button("Sign in")
            owner.see("Invite person")
            owner.see("Sign out of Vis")
            no_remote_agent(base)


def approve_cli(owner: Browser, remote: RemoteCli) -> None:
    owner.open(REMOTE_IDENTITY)
    owner.see("Invite person")
    owner.button("My devices")
    owner.see("My devices")
    owner.button("Add CLI device")
    owner.see("Waiting for the CLI device…")
    code = remote.pair(owner.copy("Copy CLI pairing code"))
    remote.refused("REMOTE CLI authenticated without owner approval")
    owner.see("Approve CLI device")
    require(
        owner.run("get", "text", "output[aria-label=Number]") == code,
        "Native CLI and owner comparison codes differ",
    )
    owner.button("Approve CLI device")
    owner.see("CLI device added")
    owner.button("Back to People")


def grant_sdk(local: Installation, *gateway: str) -> None:
    args = [*gateway, "sdk", "grant", "projects-read"]
    with terminal(local.vis, args, local.env) as child:
        child.expect_exact("Type GRANT to confirm: ")
        child.sendline("GRANT")
        child.expect_exact(pexpect.EOF)
        child.close()
        require(child.exitstatus == 0, "operator did not grant SDK access")


def check_operator(local: Installation, remote: RemoteCli) -> None:
    # Keep one Python client alive across revoke and regrant. Only stage
    # markers cross the PTY; no CLI diagnostics or data are recorded.
    env = dict(local.env, PATH=f"{local.vis.parent}:{local.env['PATH']}")
    script = """
import asyncio

from blockether.vis import AsyncClient, Client, errors


def denied(call):
    try:
        call()
    except errors.PermissionDenied:
        return
    raise AssertionError("unexpected SDK access")


def populated(projects):
    rows = projects["projects"]
    return next(row for row in rows if row["name"] == "Personal")["session_count"] > 0


async def check_async_routing():
    async with await AsyncClient.operator() as local:
        assert populated(await local.routes.get_projects())
    async with await AsyncClient.remote("office") as remote:
        assert not populated(await remote.routes.get_projects())


denied(Client.operator)
denied(lambda: Client.remote("office"))
input("DENIED")
with Client.operator() as local:
    assert populated(local.routes.get_projects())
    denied(local.routes.get_sessions)
    denied(lambda: Client.remote("office"))
    input("LOCAL_OK")
    with Client.remote("office") as remote:
        assert not populated(remote.routes.get_projects())
        input("REMOTE_OK")
        denied(remote.routes.get_projects)
        denied(lambda: Client.remote("office"))
        assert populated(local.routes.get_projects())
        input("REVOKED")
        denied(remote.routes.get_projects)
        assert populated(local.routes.get_projects())
        with Client.remote("office") as fresh:
            assert not populated(fresh.routes.get_projects())
            input("REGRANTED")
            assert not populated(fresh.routes.get_projects())
            asyncio.run(check_async_routing())
print("SDK_OK")
"""
    with terminal(Path(sys.executable), ["-I", "-B", "-c", script], env) as child:
        child.expect_exact("DENIED")
        grant_sdk(local)
        child.sendline("")
        child.expect_exact("LOCAL_OK")
        grant_sdk(local, "--gateway", "office")
        child.sendline("")
        child.expect_exact("REMOTE_OK")
        revoke = remote.cli("sdk", "revoke", "projects-read")
        require(revoke.returncode == 0, "REMOTE SDK revoke failed")
        child.sendline("")
        child.expect_exact("REVOKED")
        remote.status()
        grant_sdk(local, "--gateway", "office")
        child.sendline("")
        child.expect_exact("REGRANTED")
        remote.logout()
        child.sendline("")
        child.expect_exact("SDK_OK")
        child.expect_exact(pexpect.EOF)
        child.close()
        require(child.exitstatus == 0, "operator SDK failed")
    remote.refused("SDK access signed the REMOTE CLI back in")
    remote.login()


def check_voice(owner: Browser) -> None:
    owner.open(REMOTE_IDENTITY)
    owner.see("Personal")
    new_personal_session(owner)
    # Hold the microphone prompt. Companion requests a ticket in parallel.
    # Do not record, fetch an ASR model or export any browser credentials.
    owner.evaluate("""(() => {
      navigator.mediaDevices.getUserMedia = () => new Promise(() => {});
      window.WebSocket = class extends WebSocket {
        constructor(...args) {
          super(...args);
          window.voiceAttempt = true;
          this.addEventListener('open', () => {
            const url = new URL(this.url);
            window.voiceReady = url.protocol === 'wss:' && url.host === location.host
              && !url.search && this.protocol === 'vis-voice.v1';
            this.close();
          });
        }
      };
      return true;
    })()""")
    mic = 'button[aria-label="Dictate message"]:enabled'
    wait_for(lambda: owner.selector(mic), "missing enabled dictation button")
    owner.button("Dictate message")
    wait_for(
        lambda: owner.evaluate("window.voiceAttempt === true") == "true",
        "Companion did not request a voice socket",
    )
    wait_for(
        lambda: owner.evaluate("window.voiceReady === true") == "true", "no voice WSS"
    )
    owner.run("reload")


def native_scenario(
    local: Installation, vis: Path, base: Path, owner: Browser, env: dict[str, str]
) -> None:
    remote = RemoteCli(local)
    with boot_remote(vis, base, env), owner.session():
        with local.boot():
            with stage("Reject a mismatched TLS name and do not follow a redirect"):
                remote.reject_endpoint("wrong-name", "https://127.0.0.1:8445")
                remote.reject_endpoint("redirect", "https://localhost:8444")
                tls = owner.work / "tls"
                require(
                    (tls / "wrong.log").read_text().splitlines() == ["403"],
                    "HTTP sent after TLS mismatch",
                )
                require(
                    (tls / "redirect.log").read_text().splitlines() == ["307"],
                    "expected one redirect",
                )
                require(
                    (owner.work / "tls/sink.log").stat().st_size == 0,
                    "CLI followed redirect",
                )
            with stage("Reject a mismatched Vis gateway ID over trusted HTTPS"):
                owner.open(REMOTE_IDENTITY)
                owner.see("Invite person")
                owner.button("My devices")
                owner.button("Add CLI device")
                owner.see("Waiting for the CLI device…")
                offer = owner.copy("Copy CLI pairing code")
                require(NATIVE_OFFER.fullmatch(offer), "missing real offer")
                prefix, gateway, human, secret = offer.rsplit(":", 3)
                other = ("1" if gateway[0] == "0" else "0") + gateway[1:]
                remote.reject_offer("wrong-id", f"{prefix}:{other}:{human}:{secret}")
                require(
                    (tls / "begin.log").read_text().splitlines() == ["200"],
                    "missing successful TLS challenge",
                )
                owner.button("Back to People")
            with stage("Offer and approve REMOTE Native CLI in Companion"):
                approve_cli(owner, remote)
            with stage("Authenticate REMOTE CLI twice and verify alias routing"):
                remote.status()
                remote.status()
                remote.check_routing()
            with stage("Grant and revoke scoped LOCAL and REMOTE operator SDK access"):
                check_operator(local, remote)
        with stage("Refuse REMOTE CLI while its LOCAL agent is offline"):
            offline = remote.cli("gateway", "status")
            require(
                offline.returncode > 0
                and "Cannot connect to a verified LOCAL gateway." in offline.stderr,
                "REMOTE CLI did not require a running verified LOCAL agent",
            )
        with local.boot():
            with stage("Restore REMOTE CLI enrollment after restarting LOCAL"):
                remote.status()
                remote.check_routing()
                for target in (local, remote):
                    result = target.cli("sdk", "check", "projects-read")
                    require(result.returncode == 3, "SDK grant survived LOCAL restart")
            with stage("Sign out of REMOTE Web without ending REMOTE CLI access"):
                owner.open(REMOTE_IDENTITY)
                owner.see("Sign out of Vis")
                owner.button("Sign out of Vis")
                owner.see("Signed out on this browser.")
                remote.status()
                owner.button("Sign in")
                owner.see("Invite person")
            with stage("Sign out and explicitly sign back in to REMOTE CLI"):
                remote.logout()
                remote.login()
                remote.lists()
            with stage("Revoke REMOTE CLI from Companion and keep LOCAL access"):
                owner.button("My devices")
                owner.see("CLI device ·")
                wait_for(
                    lambda: owner.selector(REMOVE_OTHER_DEVICE),
                    "CLI device is not listed",
                )
                owner.run("click", REMOVE_OTHER_DEVICE)
                owner.button("Remove device")
                wait_for(
                    lambda: "CLI device ·" not in owner.body(),
                    "revoked CLI device is still listed",
                )
                remote.refused("REMOTE CLI status survived owner revocation")
                remote.refused("revoked REMOTE CLI could sign in again", "login")
                require(local.status(), "REMOTE revocation ended LOCAL CLI access")
            with stage("Forget the revoked alias and pair a new CLI device"):
                require(
                    remote.cli("gateway", "forget").returncode == 0, "forget failed"
                )
                remote.refused("forgotten device could still log in", "login")
                approve_cli(owner, remote)
                remote.login()
            with stage("Open Companion dictation over authenticated WSS"):
                check_voice(owner)


@contextmanager
def tls_proxy(work: Path, env: dict[str, str]) -> Iterator[None]:
    for port in (8443, 8444, 8445, 8446):
        check_port(port)
    root = work / "tls"
    root.mkdir(mode=0o700)

    def tool(*args: str) -> None:
        subprocess.run(
            args, cwd=root, env=env, capture_output=True, check=True, timeout=20
        )

    with stage("Prepare private TLS trust and a loopback reverse proxy"):
        tool(
            "openssl",
            "req",
            "-x509",
            "-newkey",
            "rsa:2048",
            "-nodes",
            "-days",
            "1",
            "-subj",
            "/CN=Vis E2E CA",
            "-addext",
            "basicConstraints=critical,CA:TRUE",
            "-addext",
            "keyUsage=critical,keyCertSign,cRLSign",
            "-keyout",
            "ca.key",
            "-out",
            "ca.pem",
        )
        tool(
            "openssl",
            "req",
            "-new",
            "-newkey",
            "rsa:2048",
            "-nodes",
            "-subj",
            "/CN=localhost",
            "-keyout",
            "leaf.key",
            "-out",
            "leaf.csr",
        )
        (root / "extensions").write_text(
            "subjectAltName=DNS:localhost\nextendedKeyUsage=serverAuth\nbasicConstraints=CA:FALSE\n"
        )
        tool(
            "openssl",
            "x509",
            "-req",
            "-in",
            "leaf.csr",
            "-CA",
            "ca.pem",
            "-CAkey",
            "ca.key",
            "-CAcreateserial",
            "-days",
            "1",
            "-extfile",
            "extensions",
            "-out",
            "leaf.pem",
        )
        tool(
            "openssl",
            "verify",
            "-x509_strict",
            "-verify_hostname",
            "localhost",
            "-CAfile",
            "ca.pem",
            "leaf.pem",
        )
        for parent in (Path(env["HOME"]) / ".pki", Path(env["XDG_DATA_HOME"]) / "pki"):
            db = parent / "nssdb"
            db.mkdir(parents=True)
            tool("certutil", "-N", "-d", f"sql:{db}", "--empty-password")
            tool(
                "certutil",
                "-A",
                "-d",
                f"sql:{db}",
                "-n",
                "Vis E2E",
                "-t",
                "C,,",
                "-i",
                "ca.pem",
            )
        env["SSL_CERT_FILE"] = str(root / "ca.pem")
        (root / "nginx.conf").write_text("""daemon off;
master_process off;
pid nginx.pid;
error_log /dev/null;
events {}
http {
 log_format outcome '$status';
 access_log off;
 client_body_temp_path body;
 proxy_temp_path proxy;
 fastcgi_temp_path fastcgi;
 uwsgi_temp_path uwsgi;
 scgi_temp_path scgi;
 ssl_certificate leaf.pem;
 ssl_certificate_key leaf.key;
 server {
  listen 127.0.0.1:8446 ssl;
  location / {
   proxy_pass http://127.0.0.1:7890;
   proxy_set_header Host 127.0.0.1:7890;
   proxy_next_upstream off;
  }
 }
 map $http_upgrade $connection_upgrade { default ""; websocket upgrade; }
 map $uri $pairing { default 0; /v1/identity/device/begin 1; }
 server {
  listen 127.0.0.1:8443 ssl;
  access_log begin.log outcome if=$pairing;
  location / {
   proxy_pass http://127.0.0.1:7891;
   proxy_http_version 1.1;
   proxy_set_header Host $http_host;
   proxy_set_header Upgrade $http_upgrade;
   proxy_set_header Connection $connection_upgrade;
   proxy_buffering off;
   proxy_next_upstream off;
  }
 }
 server {
  listen 127.0.0.1:8444 ssl;
  access_log redirect.log outcome;
  location = /sink { access_log sink.log outcome; return 403; }
  location / { return 307 https://localhost:8444/sink; }
 }
 server {
  listen 127.0.0.1:8445 ssl;
  access_log wrong.log outcome;
  return 403;
 }
}
""")
    with subprocess.Popen(
        ["nginx", "-p", str(root) + "/", "-e", "/dev/null", "-c", "nginx.conf"],
        env=env,
        cwd=root,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    ) as proxy:
        try:

            def ready() -> bool:
                require(proxy.poll() is None, "TLS proxy stopped")
                try:
                    with socket.create_connection((HOST, 8443), timeout=1):
                        return True
                except OSError:
                    return False

            wait_for(ready, "TLS proxy not ready")
            trust = ssl.create_default_context(cafile=str(root / "ca.pem"))
            with (
                socket.create_connection((HOST, 8445), timeout=3) as sock,
                trust.wrap_socket(sock, server_hostname="localhost") as control,
            ):
                control.sendall(
                    b"GET / HTTP/1.1\r\nHost: localhost:8445\r\nConnection: close\r\n\r\n"
                )
                require(
                    control.recv(128).startswith(b"HTTP/1.1 403"),
                    "wrong-name control failed",
                )
            yield
            require(proxy.poll() is None, "TLS proxy exited early")
        finally:
            proxy.terminate()
            try:
                proxy.wait(timeout=5)
            except subprocess.TimeoutExpired:
                proxy.kill()


def run(args: argparse.Namespace) -> None:
    with stage("Validate the isolated installation and build artifacts"):
        require(sys.platform == "linux", "use an isolated Linux runner")
        require(args.restarts >= 0, "--restarts must be nonnegative")
        work = args.work.resolve(strict=True)
        info = work.stat()
        require(
            stat.S_ISDIR(info.st_mode)
            and info.st_uid == os.getuid()
            and stat.S_IMODE(info.st_mode) == 0o700
            and not any(work.iterdir()),
            "work directory must be empty, owned by this user, and mode 0700",
        )
        base = work / "fed"
        remote_work = work / "remote"
        remote_base = remote_work / "installation"
        vis = executable(args.vis, "LOCAL Vis is not executable")
        remote_vis = executable(args.remote_vis, "REMOTE Vis is not executable")
        require(
            not vis.samefile(remote_vis), "LOCAL and REMOTE must use separate binaries"
        )
        check_build_pin(remote_vis, remote_base / "gateway")
        fixture = executable(args.fixture, "fixture is not executable")
        for binary in (vis, fixture):
            check_build_pin(binary, base / "gateway")
        chromium = Path(os.environ.get("CHROMIUM", ""))
        require(chromium.is_absolute(), "CHROMIUM must be an absolute executable path")
        chromium = executable(chromium, "CHROMIUM is not executable")
        spel_on_path = shutil.which("spel")
        if not spel_on_path:
            raise Failure("Spel is not on PATH")
        spel = Path(spel_on_path).resolve(strict=True)
        runtimes = vis.parent / "resources" / "runtimes"
        require(
            any(runtimes.glob("*/*/vis-runtime.json")),
            "staged runtime packages were not found",
        )
        require(
            (remote_vis.parent / "vis-web" / "index.html").is_file(),
            "staged REMOTE Companion assets were not found",
        )
        check_port()
        check_port(REMOTE_PORT)
        env = private_env(work)
        remote_work.mkdir(mode=0o700)
        remote_env = dict(
            private_env(remote_work),
            VIS_HOME=str(remote_base / "home"),
        )

    with tls_proxy(work, env):
        exercise(
            args,
            work,
            env,
            remote_env,
            vis,
            remote_vis,
            remote_base,
            base,
            spel,
            chromium,
            fixture,
            runtimes,
        )


def exercise(
    args: argparse.Namespace,
    work: Path,
    env: dict[str, str],
    remote_env: dict[str, str],
    vis: Path,
    remote_vis: Path,
    remote_base: Path,
    base: Path,
    spel: Path,
    chromium: Path,
    fixture: Path,
    runtimes: Path,
) -> None:
    remote_owner = Browser(
        spel, chromium, work, "remote-owner", env, origin=REMOTE_ORIGIN
    )
    # A cold Spel install resolves the browser driver. Do this before the
    # short-lived owner invitation and without sending the invitation to setup.
    with stage("Prepare the isolated browser driver"), remote_owner.session():
        remote_owner.active = True
        remote_owner.run("open", "about:blank", timeout=240)
    remote_scenario(remote_vis, remote_base, remote_owner, remote_env)

    installation = Installation(vis, base, env)
    owner = Browser(spel, chromium, work, "owner", env)
    member = Browser(spel, chromium, work, "member", env)
    probe = PythonProbe(installation.cli_socket)
    # The HTTP server may print uncaught handler errors. Only stage failures may leave the harness.
    with (
        open(os.devnull, "w") as sink,
        redirect_stderr(sink),
        adapter.provider(chat=probe) as port,
        terminal(
            fixture, ["identity_e2e_fixture", "--ignored", "--nocapture"], env
        ) as host,
    ):
        with stage("Create the fresh LOCAL fixture and stage the provider"):
            host.expect_exact("IDENTITY_READY")
            require(
                (base / "gateway" / "host.json").is_file(),
                "fixture did not create its pinned grant",
            )
            for root in (base, remote_base):
                home = root / "home"
                shutil.copytree(runtimes, home / "runtimes", symlinks=True)
                (root / "project").mkdir()
                adapter.configure(root, port, state=home)
        with stage("Exercise both LOCAL gateway boots"):
            scenario(installation, host, owner, member, probe, args.restarts)
        with stage("Exercise REMOTE Native CLI using the separate LOCAL agent"):
            native_scenario(
                installation, remote_vis, remote_base, remote_owner, remote_env
            )
        with stage("Finish the Rust fixture"):
            host.sendline("done")
            host.expect_exact("test result: ok. 1 passed")
            host.expect(pexpect.EOF)
            host.close()
            require(host.exitstatus == 0, "fixture did not exit successfully")


def interrupted(_number: int, _frame: object) -> None:
    raise KeyboardInterrupt


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("vis", type=Path, metavar="PATH_TO_VIS")
    parser.add_argument("remote_vis", type=Path, metavar="PATH_TO_REMOTE_VIS")
    parser.add_argument("fixture", type=Path, metavar="PATH_TO_FIXTURE")
    parser.add_argument("work", type=Path, metavar="EMPTY_PRIVATE_WORK_DIRECTORY")
    parser.add_argument(
        "--restarts",
        type=int,
        default=0,
        help="additional restarts between the two gateway boots",
    )
    args = parser.parse_args()
    os.umask(0o077)
    signal.signal(signal.SIGTERM, interrupted)
    try:
        run(args)
    except Failure as error:
        print(f"FAIL: {error}", file=sys.stderr)
        return 1
    except KeyboardInterrupt:
        print("FAIL: Identity E2E interrupted", file=sys.stderr)
        return 1
    except Exception as error:
        print(f"FAIL: Identity E2E: {type(error).__name__}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
