"""Regression coverage for SDK types under Pyright standard checks."""

import ast
import importlib.util
import json
import re
import subprocess
import sys
from pathlib import Path

import blockether.vis as vis

_SYMBOL_TAG_FIXTURE = """from typing import assert_type

import blockether.vis as vis


ext = vis.Extension("typing-fixture", description="Typing fixtures.")


def _knows(tag: vis.types.ToolTag) -> bool:
    try:
        ext.method(tag=tag)
    except ValueError:
        return False
    return True


def known_tag() -> vis.types.ToolTag:
    return "verification" if _knows("verification") else "observation"


CHECK = known_tag()


def bind(fn, *, tag: vis.types.ToolTag = "observation"):
    return ext.method(tag=tag)(fn)


bind(print, tag=CHECK)
assert_type(CHECK, vis.types.ToolTag)
UNKNOWN: vis.types.ToolTag = "unknown"
"""

_SETTING_FIXTURE = """from typing import assert_type

import blockether.vis as vis

ext = vis.Extension("typing-fixture", description="Typing fixtures.")
ENABLED = ext.setting("enabled", label="Desktop alerts", default=True)
LEVEL = ext.setting(
    "level", label="Level", default="fast", type="enum", choices=["fast", "slow"]
)


def start(*, enabled: bool) -> None: ...


def context(env):
    start(enabled=ENABLED.get())
    assert_type(ENABLED, vis.Setting[bool])
    assert_type(ENABLED.get(), bool)
    assert_type(LEVEL.get(), str)
"""

_SESSION_FIXTURE = """from typing import assert_type

from blockether.vis import Session
from blockether.vis.types import TurnRecord


def start(project: str, group: str) -> Session:
    options = Session.options(project)
    assert_type(options["root"], str)
    session = Session.create(**options)
    session.update(title="Run")
    return Session.create(group=group, timeout=30.0, **options)


def answer(session: Session) -> str | None:
    rows = session.turns(status="queued")
    assert_type(rows, list[TurnRecord])
    assert_type(rows[0]["turn_id"], str)
    assert_type(rows[0]["created_at"], int)
    record = session.read()
    assert_type(record, Session)
    assert_type(record.title, str | None)
    assert_type(record.created_at, int | None)
    assert_type(record.turn_count, int | None)
    session.send("Hello", provider="p", model="m", attachments=["upload-1"])
    return record.title


WRONG = Session.create(timeout="text")
"""


_EVENTS_FIXTURE = """from typing import Literal, assert_type

from collections.abc import Iterator
from blockether.vis import Session, aio
from blockether.vis.types import Event


def follow(session: Session) -> list[str]:
    events = session.events(cursor=0, idle_timeout=5.0)
    assert_type(events, Iterator[Event])
    return [event.type for event in events]


async def follow_async() -> list[Event]:
    session = await aio.Session.current()
    seen: list[Event] = []
    async for event in session.events(reconnects=0):
        assert_type(event.session_id, str)
        seen.append(event)
    return seen


def answers(session: Session) -> list[str]:
    # A check of `type` narrows `data` to the payload of that event type (#487).
    found: list[str] = []
    for event in session.events(idle_timeout=5.0):
        if event.type == "turn.completed":
            assert_type(event.turn_id, str)
            assert_type(event.data["status"], str)
            found.append(event.data["status"])
        elif event.type == "queue.paused":
            assert_type(event.data["held"], int)
        elif event.type == "content.block.delta":
            assert_type(event.data["field"], Literal["text", "markdown"])
            found.append(event.data["state"])
    return found


def wrong(session: Session) -> None:
    session.events(idle_timeout="5")
"""


# These evals modules import the optional `harbor` extra.
_HARBOR_MODULES = ("agent.py", "check.py", "environment.py", "judge.py")


_EXTENSION_FIXTURE = """from typing import assert_type

import blockether.vis as vis
from blockether.vis import Model, Session


def build(keys: list[str]) -> None:
    vis.ui.canvas("items", selected_ids=keys)


def bound(session_id: str) -> Session:
    assert_type(Session.current(), Session)
    assert_type(Model.list(), list[Model])
    assert_type(Session.get(session_id), Session)
    return Session.current()


def forbidden() -> None:
    vis.sounds.missing()
    Session.limits("provider")
    Session.current().views.list_inputs()
    Session.current().group.clear()
"""


_POLYMORPHIC_FIXTURE = """from typing import assert_type

import blockether.vis as vis
from blockether.vis import Agent, Council, Session
from blockether.vis.types import CouncilEntry, CouncilPage, CouncilThread, JSONValue, TurnRecord
from pydantic import BaseModel


def pages(council: Council) -> None:
    assert_type(council.read(), CouncilPage[CouncilEntry])
    assert_type(council.threads().entries[0], CouncilThread)
    wrong: CouncilPage[CouncilEntry] = council.threads().entries[0]  # error
    print(wrong)


def views() -> None:
    assert_type(vis.View.open("Title"), vis.View)
    assert_type(vis.View.open("Title", placement="session"), vis.View)
    assert_type(vis.View.open("Title", placement="attachment"), vis.View)
    wrong: Session = vis.View.open("Title")  # error
    print(wrong)


class Result(BaseModel):
    count: int


def runs(agent: Agent, session: Session, model: type[Result] | None) -> None:
    assert_type(agent.run("One", response_model=Result), Result)
    assert_type(agent.run("Two", response_model=model), TurnRecord | Result)
    assert_type(session.run("Three", response_model=model), TurnRecord | Result)
    wrong: Result = session.run("Four", response_model=model)  # error
    print(wrong)


def answer(value: vis.hitl.Answer, default: Result) -> None:
    assert_type(value["count"], JSONValue)
    assert_type(value.get("count"), JSONValue)
    assert_type(value.get("count", default), JSONValue | Result)
    wrong: int = value.get("count")  # error
    print(wrong)
"""


def test_polymorphic_returns_keep_the_requested_type(tmp_path):
    fixture = tmp_path / "polymorphic_calls.py"
    fixture.write_text(_POLYMORPHIC_FIXTURE)
    result = _pyright(tmp_path, fixture, mode="strict")
    diagnostics = json.loads(result.stdout)["generalDiagnostics"]
    expected = [
        (index, "reportAssignmentType")
        for index, line in enumerate(_POLYMORPHIC_FIXTURE.splitlines())
        if line.endswith("# error")
    ]
    assert [
        (item["range"]["start"]["line"], item["rule"]) for item in diagnostics
    ] == expected, result.stdout


def _pyright(tmp_path, *targets, ignore=(), mode="standard"):
    config = tmp_path / "pyrightconfig.json"
    settings = {"typeCheckingMode": mode, "pythonVersion": "3.12"}
    if ignore:
        settings["ignore"] = [str(path) for path in ignore]
    config.write_text(json.dumps(settings))
    command = [
        sys.executable,
        "-m",
        "pyright",
        "--project",
        str(config),
        "--pythonpath",
        sys.executable,
        "--warnings",
        "--outputjson",
        *(str(target) for target in targets),
    ]
    return subprocess.run(command, capture_output=True, text=True, check=False)


def test_public_symbols_have_no_ambiguous_type():
    # A public attribute without an annotation can get a different type in each
    # type checker. Pyright reports it as ambiguous or unknown.
    command = [
        sys.executable,
        "-m",
        "pyright",
        "--pythonpath",
        sys.executable,
        "--outputjson",
        "--ignoreexternal",
        "--verifytypes",
        "blockether.vis",
    ]
    result = subprocess.run(command, capture_output=True, text=True, check=False)
    counts = json.loads(result.stdout)["typeCompleteness"]["exportedSymbolCounts"]
    assert counts["withAmbiguousType"] == 0, result.stdout


def test_sdk_sources_pass_pyright_standard(tmp_path):
    # The SDK ships py.typed, so type checkers trust its annotations. Each
    # standard-mode finding needs a fix or an explicit suppression (#315).
    package = Path(vis.__file__).resolve().parent
    ignore = ()
    if importlib.util.find_spec("harbor") is None:
        ignore = [package / "evals" / name for name in _HARBOR_MODULES]
    result = _pyright(tmp_path, package, ignore=ignore)
    assert result.returncode == 0, result.stdout + result.stderr
    summary = json.loads(result.stdout)["summary"]
    shipped = sum(path.suffix in {".py", ".pyi"} for path in package.rglob("*"))
    assert summary["filesAnalyzed"] == shipped


def test_symbol_tag_types_tags_in_variables(tmp_path):
    # A tag in a variable or a helper parameter needs a public type (#313).
    # The alias still rejects a tag that Vis does not know.
    fixture = tmp_path / "symbol_tag.py"
    fixture.write_text(_SYMBOL_TAG_FIXTURE)
    result = _pyright(tmp_path, fixture)
    report = json.loads(result.stdout)
    found = [
        (item["range"]["start"]["line"], item["rule"])
        for item in report["generalDiagnostics"]
    ]
    unknown = _SYMBOL_TAG_FIXTURE.splitlines().index(
        'UNKNOWN: vis.types.ToolTag = "unknown"'
    )
    assert found == [(unknown, "reportAssignmentType")], result.stdout


def test_setting_value_has_the_type_of_its_default(tmp_path):
    # A boolean setting reads a bool and a choice setting reads a str (#314).
    fixture = tmp_path / "setting_value.py"
    fixture.write_text(_SETTING_FIXTURE)
    result = _pyright(tmp_path, fixture)
    assert result.returncode == 0, result.stdout + result.stderr


_ROUTES_FIXTURE = """from typing import assert_type

from blockether.vis import AsyncClient, Client


def sync_routes(client: Client) -> None:
    caps = client.routes.get_capabilities()
    assert_type(caps["features"]["voice"]["enabled"], bool)
    assert_type(caps["features"]["speech"]["is_enabled"], bool)
    assert_type(caps["features"]["push"]["provider"], str)
    voice = client.routes.post_voice_model()
    status = client.routes.delete_apps("view")
    print(voice["status"], status)


async def async_routes(client: AsyncClient) -> None:
    voice = await client.routes.post_voice_model()
    status = await client.routes.delete_apps("view")
    print(voice["status"], status)
"""


def test_every_low_level_route_has_a_known_type_under_pyright_strict(tmp_path):
    # Routes added with setattr were unknown attributes to type checkers (#527).
    fixture = tmp_path / "routes.py"
    fixture.write_text(_ROUTES_FIXTURE)
    result = _pyright(tmp_path, fixture, mode="strict")
    assert result.returncode == 0, result.stdout + result.stderr


def test_session_calls_have_known_types_under_pyright_strict(tmp_path):
    # `sessions.create(**layer.sessions.options(project))` is the documented call.
    # It and the turn calls of a session must have no unknown type for a strict
    # caller. Only the wrong argument of the last line is a finding.
    fixture = tmp_path / "session_calls.py"
    fixture.write_text(_SESSION_FIXTURE)
    result = _pyright(tmp_path, fixture, mode="strict")
    report = json.loads(result.stdout)
    found = [
        (item["range"]["start"]["line"], item["rule"])
        for item in report["generalDiagnostics"]
    ]
    wrong = _SESSION_FIXTURE.splitlines().index(
        'WRONG = Session.create(timeout="text")'
    )
    assert found == [(wrong, "reportArgumentType")], result.stdout


def test_event_streams_have_known_types_under_pyright_strict(tmp_path):
    # `for` and `async for` over `Session.events` yield typed events (#485,
    # #487). Only an unknown payload key and the wrong argument are findings.
    fixture = tmp_path / "event_streams.py"
    fixture.write_text(_EVENTS_FIXTURE)
    result = _pyright(tmp_path, fixture, mode="strict")
    report = json.loads(result.stdout)
    found = [
        (item["range"]["start"]["line"], item["rule"])
        for item in report["generalDiagnostics"]
    ]
    lines = _EVENTS_FIXTURE.splitlines()
    unknown = lines.index('            found.append(event.data["state"])')
    wrong = lines.index('    session.events(idle_timeout="5")')
    assert found == [
        (unknown, "reportGeneralTypeIssues"),
        (unknown, "reportUnknownArgumentType"),
        (wrong, "reportArgumentType"),
    ], result.stdout


def test_extension_types_match_host_capabilities(tmp_path):
    fixture = tmp_path / "extension_calls.py"
    fixture.write_text(_EXTENSION_FIXTURE)
    result = _pyright(tmp_path, fixture)
    diagnostics = json.loads(result.stdout)["generalDiagnostics"]
    lines = _EXTENSION_FIXTURE.splitlines()
    assert [item["range"]["start"]["line"] for item in diagnostics] == [
        lines.index(call)
        for call in (
            "    vis.sounds.missing()",
            '    Session.limits("provider")',
            "    Session.current().views.list_inputs()",
            "    Session.current().group.clear()",
        )
    ], result.stdout
    assert all(item["rule"] == "reportAttributeAccessIssue" for item in diagnostics)


# A raw decoder and a local file manifest have no route schema to name.
_UNTYPED_RETURNS = {
    ("Response", "json"): "It decodes any JSON body; the route methods name its type.",
}


def test_public_client_methods_return_known_types():
    # A public method names its return type, and a route method names its
    # generated response type, never a bare JSON value or no type (#487). Only
    # the methods in `_UNTYPED_RETURNS` can return `Any`.
    engine = Path(vis.__file__).resolve().parent
    classes = [
        node
        for name in ("_client.py", "_backend/_transport.py", "_backend/gateway.py")
        for node in ast.walk(ast.parse((engine / name).read_text(encoding="utf-8")))
        if isinstance(node, ast.ClassDef)
        and (not node.name.startswith("_") or node.name == "_Sessions")
    ]
    assert "Client" in {node.name for node in classes}
    untyped = set()
    for node in classes:
        for method in node.body:
            if (
                isinstance(method, ast.FunctionDef | ast.AsyncFunctionDef)
                and not method.name.startswith("_")
                and (
                    method.returns is None
                    or re.search(r"\b(?:JSONValue|Any)\b", ast.unparse(method.returns))
                )
            ):
                untyped.add((node.name, method.name))
    assert untyped == set(_UNTYPED_RETURNS)
