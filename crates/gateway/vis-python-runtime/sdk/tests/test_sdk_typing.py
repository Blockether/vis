"""Regression coverage for SDK types under Pyright standard checks."""

import ast
import json
import os
import re
import subprocess
import sys
import tomllib
from pathlib import Path
from types import SimpleNamespace

import blockether.vis as vis
import pytest
from sdk_paths import RUNTIME, SDK

_SYMBOL_TAG_FIXTURE = """from typing import assert_type

import blockether.vis as vis


ext = vis.Plugin("typing-fixture", description="Typing fixtures.")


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

ext = vis.Plugin("typing-fixture", description="Typing fixtures.")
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

from blockether.vis import Session, hitl, ui
from blockether.vis.types import SessionSendOptions, TurnRecord


def start(project: str, space: str) -> Session:
    options = Session.options(project)
    assert_type(options["root"], str)
    session = Session.create(**options)
    session.update(title="Run")
    return Session.create(spaces=[space], timeout=30.0, **options)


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
    options: SessionSendOptions = {"provider": "p", "attachments": [{"upload_id": "u1"}]}
    session.send("Hello", idempotency_key="k", **options)
    session.run("Hello", idempotency_key="k", turn_features={"retry": False})
    session.goal("Hello", iteration_budget=3, reasoning_default=None)
    hitl.ask("Go", ui.checkbox("ok", label="OK"), timeout=2.5)
    return record.title


WRONG = Session.create(timeout="text")  # error
Session.create().send("Hello", modle="m")  # error
Session.create().run("Hello", provider=1)  # error
Session.create().update(tittle="Run")  # error
hitl.ask("Go", ui.checkbox("ok"), timeout_ms=5)  # error
"""


_EVENTS_FIXTURE = """from typing import Literal, assert_type

from collections.abc import Iterator
from blockether.vis import Session, aio, ui
from blockether.vis.types import Event, TurnSettledStatus, read_event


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
            assert_type(event.data["status"], TurnSettledStatus)
            found.append(event.data["status"])
        elif event.type == "turn.interrupted":
            assert_type(event.data["status"], TurnSettledStatus)
            assert_type(event.data.get("error"), str | None)
        elif event.type == "queue.paused":
            assert_type(event.data["held"], int)
        elif event.type == "step.text":
            assert_type(event.data["field"], Literal["thinking", "assistant_prose"])
            found.append(event.data["state"])
    return found


def saved(line: dict[str, object]) -> int | None:
    event = read_event(line)
    return event.data["held"] if event.type == "queue.paused" else None


async def read_nodes() -> list[str]:
    async with await aio.View.open("Deploy", ui.status("state", "Ready")) as view:
        assert "state" in view
        view["state"].set("Deployed")
        return list(view)


def wrong(session: Session) -> None:
    session.events(idle_timeout="5")
"""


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


_ROUTES_FIXTURE = """from typing import assert_type

from blockether.vis import AsyncClient, Client


def sync_routes(client: Client) -> None:
    caps = client.routes.get_capabilities()
    assert_type(caps["features"]["voice"]["enabled"], bool)
    assert_type(caps["features"]["speech"]["is_enabled"], bool)
    assert_type(caps["features"]["push"]["devices"], int)
    voice = client.routes.post_voice_model()
    status = client.routes.delete_views_live("view")
    print(voice["status"], status)


async def async_routes(client: AsyncClient) -> None:
    voice = await client.routes.post_voice_model()
    status = await client.routes.delete_views_live("view")
    print(voice["status"], status)
"""


_VIEW_INPUT_FIXTURE = """from collections.abc import Sequence

from blockether.vis import View, types, ui


def table(columns: Sequence[types.ViewTableColumn]) -> ui.BuiltNode:
    return ui.table("builds", columns=columns)


def fill(view: View, rows: list[types.ViewRow]) -> None:
    view["builds"].replace(rows)
    ui.Table(view, "builds", "table").replace(rows)


def nodes(
    badge: types.ViewBadgeItem,
    card: types.ViewCanvasCard,
    lane: types.ViewLane,
    message: types.ViewMessage,
    step: types.ViewStep,
    thread: types.ViewThread,
) -> list[ui.BuiltNode]:
    result = [ui.badge("badges", badges=[badge])]
    result.append(ui.canvas("map", cards=[card, ui.canvas.card("a", "A")], threads=[thread]))
    result.append(ui.timeline("lanes", lanes=[lane]))
    result.append(ui.thread("talk", messages=[message]))
    result.append(ui.steps("steps", steps=[step, {"id": "b", "label": "B", "tone": "ok"}]))
    result.append(ui.flex("row", ui.grid("grid", *result, min_width="sm"), gap="lg"))
    return result


View.open("Built", table([]), [ui.paragraph("Plain")])
View.open("Written", {"id": "a", "type": "paragraph", "text": "Plain"})
View.open("Written", {"id": "a", "type": "paragraph", "txt": "Plain"})  # error
ui.flex("wide", gap="wide")  # error
ui.plaintext("slug", label="Slug", min_length=3, icon="hash", validate=[str.isdigit])
ui.slider("size", label="Size", min=1, max=9, step=0.5, is_required=True)
ui.slider("size", label="Size", mim=1)  # error
ui.checkbox("ok", label=1)  # error
"""


# A `pyright: strict` comment sets the mode of one file. It goes last: line numbers stay.
_STRICT = "\n# pyright: strict\n"
_EXAMPLES = {
    "symbol_tag.py": _SYMBOL_TAG_FIXTURE,
    "setting_value.py": _SETTING_FIXTURE,
    "extension_calls.py": _EXTENSION_FIXTURE,
    "session_calls.py": _SESSION_FIXTURE + _STRICT,
    "event_streams.py": _EVENTS_FIXTURE + _STRICT,
    "polymorphic_calls.py": _POLYMORPHIC_FIXTURE + _STRICT,
    "routes.py": _ROUTES_FIXTURE + _STRICT,
    "view_inputs.py": _VIEW_INPUT_FIXTURE,
}


#: The code of the extension worker and of the session worker.
_WORKERS = (RUNTIME / "package/session", RUNTIME / "resources/vis-python")


def _pyright_report(root):
    """Check the SDK, the workers and every example in one Pyright process."""
    package = Path(vis.__file__).resolve().parent
    for name, source in _EXAMPLES.items():
        # An author checks a plugin with the standard rules, not with those of the SDK.
        text = source if "# pyright:" in source else f"{source}\n# pyright: standard\n"
        (root / name).write_text(text, encoding="utf-8")
    project = tomllib.loads((SDK / "pyproject.toml").read_text(encoding="utf-8"))
    settings = project["tool"]["pyright"]
    for name in ("include", "venvPath", "venv"):
        del settings[name]
    # Pyright takes only relative paths. The package can be an installed copy.
    base = os.path.relpath(package, root.resolve())
    settings["strict"] = [
        f"{base}/{name.removeprefix('src/blockether/vis/')}"
        for name in settings["strict"]
    ]
    # The workers import their modules by name, not from a package.
    settings["extraPaths"] = [
        os.path.relpath(path, root.resolve()) for path in _WORKERS
    ]
    config = root / "pyrightconfig.json"
    config.write_text(json.dumps(settings), encoding="utf-8")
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
        str(package),
        *map(str, _WORKERS),
        *(str(root / name) for name in _EXAMPLES),
    ]
    result = subprocess.run(command, capture_output=True, text=True, check=False)
    return json.loads(result.stdout)


@pytest.fixture(scope="module")
def pyright(tmp_path_factory):
    """The one Pyright report of this test run. The tests only read their part.

    A start costs seconds, so the first test worker writes the report and the others wait.
    """
    import fcntl

    base = tmp_path_factory.getbasetemp()
    if os.environ.get("PYTEST_XDIST_WORKER"):
        base = base.parent  # The folder that all workers of this run share.
    root = base / "pyright"
    root.mkdir(exist_ok=True)
    saved = root / "report.json"
    with (root / "lock").open("w") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if not saved.exists():
            text = json.dumps(_pyright_report(root))
            saved.write_text(text, encoding="utf-8")
    report = json.loads(saved.read_text(encoding="utf-8"))
    found = {}
    for item in report["generalDiagnostics"]:
        found.setdefault(Path(item["file"]).name, []).append(item)
        if not Path(item["file"]).resolve().is_relative_to(root.resolve()):
            found.setdefault("sdk", []).append(item)
    return SimpleNamespace(
        summary=report["summary"], found=lambda name: found.get(name, [])
    )


def _places(items):
    return [(item["range"]["start"]["line"], item["rule"]) for item in items]


def test_polymorphic_returns_keep_the_requested_type(pyright):
    found = pyright.found("polymorphic_calls.py")
    expected = [
        (index, "reportAssignmentType")
        for index, line in enumerate(_POLYMORPHIC_FIXTURE.splitlines())
        if line.endswith("# error")
    ]
    assert _places(found) == expected, found


def test_sdk_sources_pass_pyright_standard(pyright):
    # The SDK ships py.typed, so type checkers trust its annotations. Each
    # standard-mode finding needs a fix or an explicit suppression (#315).
    package = Path(vis.__file__).resolve().parent
    assert pyright.found("sdk") == []
    shipped = sum(
        path.suffix in {".py", ".pyi"}
        for folder in (package, *_WORKERS)
        for path in folder.rglob("*")
    )
    assert pyright.summary["filesAnalyzed"] == shipped + len(_EXAMPLES)


def test_symbol_tag_types_tags_in_variables(pyright):
    # A tag in a variable or a helper parameter needs a public type (#313).
    # The alias still rejects a tag that Vis does not know.
    found = pyright.found("symbol_tag.py")
    unknown = _SYMBOL_TAG_FIXTURE.splitlines().index(
        'UNKNOWN: vis.types.ToolTag = "unknown"'
    )
    assert _places(found) == [(unknown, "reportAssignmentType")], found


def test_setting_value_has_the_type_of_its_default(pyright):
    # A boolean setting reads a bool and a choice setting reads a str (#314).
    assert pyright.found("setting_value.py") == []


def test_ui_builders_take_the_wire_types(pyright):
    # A value typed with the wire type of an item goes into its builder, and what a
    # builder gives goes into a view. An unknown key or word is a finding.
    found = pyright.found("view_inputs.py")
    expected = [
        index
        for index, line in enumerate(_VIEW_INPUT_FIXTURE.splitlines())
        if line.endswith("# error")
    ]
    assert [line for line, _ in _places(found)] == expected, found


def test_every_low_level_route_has_a_known_type_under_pyright_strict(pyright):
    # Routes added with setattr were unknown attributes to type checkers (#527).
    assert pyright.found("routes.py") == []


def test_session_calls_have_known_types_under_pyright_strict(pyright):
    # `sessions.create(**layer.sessions.options(project))` is the documented call.
    # It and the turn calls of a session must have no unknown type for a strict
    # caller. A wrong option has the name or the type that the contract does not have.
    found = pyright.found("session_calls.py")
    expected = [
        index
        for index, line in enumerate(_SESSION_FIXTURE.splitlines())
        if line.endswith("# error")
    ]
    assert [line for line, _ in _places(found)] == expected, found


def test_event_streams_have_known_types_under_pyright_strict(pyright):
    # `for` and `async for` over `Session.events` yield typed events (#485,
    # #487). Only an unknown payload key and the wrong argument are findings.
    found = pyright.found("event_streams.py")
    lines = _EVENTS_FIXTURE.splitlines()
    unknown = lines.index('            found.append(event.data["state"])')
    wrong = lines.index('    session.events(idle_timeout="5")')
    assert _places(found) == [
        (unknown, "reportGeneralTypeIssues"),
        (unknown, "reportUnknownArgumentType"),
        (wrong, "reportArgumentType"),
    ], found


def test_extension_types_match_host_capabilities(pyright):
    diagnostics = pyright.found("extension_calls.py")
    lines = _EXTENSION_FIXTURE.splitlines()
    assert [item["range"]["start"]["line"] for item in diagnostics] == [
        lines.index(call)
        for call in (
            "    vis.sounds.missing()",
            '    Session.limits("provider")',
            "    Session.current().views.list_inputs()",
            "    Session.current().group.clear()",
        )
    ], diagnostics
    assert all(item["rule"] == "reportAttributeAccessIssue" for item in diagnostics)


# A raw decoder and a local file manifest have no route schema to name.
_UNTYPED_RETURNS = {
    ("Response", "json"): "It decodes any JSON body; the route methods name its type.",
}


def test_public_client_methods_return_known_types():
    # A public method names its return type, and a route method names its
    # generated response type, never a bare JSON value or no type (#487). Only
    # the methods in `_UNTYPED_RETURNS` can return an open value.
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
                    or re.search(
                        r"\b(?:JSONValue|AuthorValue|Any)\b",
                        ast.unparse(method.returns),
                    )
                )
            ):
                untyped.add((node.name, method.name))
    assert untyped == set(_UNTYPED_RETURNS)
