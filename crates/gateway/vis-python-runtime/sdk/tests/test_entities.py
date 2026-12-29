"""Check that SDK entities preserve behavior across bindings and flavors."""

import asyncio
import json
import subprocess
import sys

import pytest
from blockether import vis
from blockether.vis import aio, errors
from blockether.vis._binding import Binding, bind


class Backend:
    """Return known results and record calls across both SDK flavors."""

    def __init__(self):
        self.calls = []
        self.results = {
            "Attachment.list": [{"attachment_id": "file", "filename": "file.txt"}],
            "Attachment.read": b"data",
            "Council": {"space_id": "space", "session_id": "session"},
            "Council.timeline": {"session_id": "child", "items": []},
            "Space.get": {"id": "space", "name": "A Space"},
            "Space.council": {"space_id": "space", "session_id": "session"},
            "hitl.pending": [
                {"id": "input", "session_id": "session", "title": "Input", "nodes": []}
            ],
            "InputRequest.reply": {"is_submitted": True},
            "Model.list": {"models": [{"name": "model", "provider": "provider"}]},
            "Session.list": {"sessions": [{"id": "session"}], "has_more": False},
            "Session.read": {"id": "session", "title": "Saved"},
            "Shell": {"id": "shell", "session_id": "session", "status": "running"},
            "Shell.poll": None,
            "Shell.wait": {
                "id": "shell",
                "session_id": "session",
                "status": "done",
                "out": "ok",
                "exit": 0,
            },
            "Shell.stop": {"id": "shell", "status": "done"},
            "View.open": {
                "view_id": "view",
                "view": {"title": "Test", "placement": "session"},
            },
            "View.close": {},
            "Voice.list": [{"id": "voice", "label": "Voice", "engine": "engine"}],
            "Voice.sample": b"audio",
        }

    def call(self, op, args, binding):
        self.calls.append((op, args, binding.session_id))
        return self.results[op]

    async def acall(self, op, args, binding):
        return self.call(op, args, binding)


def test_a_script_starts_without_the_generated_types():
    # They take as long to load as the whole rest of the SDK, and only a type hint needs them.
    code = """
import sys
from blockether.vis import Session, View, types, ui
assert 'blockether.vis._types_generated' not in sys.modules
assert types.TurnRecord is sys.modules['blockether.vis._types_generated'].TurnRecord
"""
    subprocess.run([sys.executable, "-c", code], check=True)


@pytest.mark.parametrize("package", ["blockether.vis", "blockether.vis.aio"])
@pytest.mark.parametrize("name", sorted(vis._ENTITIES))
def test_a_script_can_import_any_entity_first(package, name):
    # The modules of the entities name each other, so the first one can find a cycle.
    code = f"from {package} import {name}"
    subprocess.run([sys.executable, "-c", code], check=True)


def test_import_has_no_transport_side_effects():
    code = """
import json
import sys
from blockether import vis
from blockether.vis import aio
print(json.dumps([name for name in sys.modules if name == 'httpx' or name.startswith('blockether.vis._backend.')]))
"""
    stdout = subprocess.check_output([sys.executable, "-c", code], text=True)
    assert json.loads(stdout) == []


def test_entities_have_the_same_results_and_binding_in_both_flavors():
    sync = Backend()
    with bind(Binding(sync, "sync", session_id="session")):
        space = vis.Space.get("space")
        council = space.council()
        assert vis.Council().id == council.id
        session = vis.Session.list()["sessions"][0]
        attachment = vis.Attachment.list(session=session)[0]
        request = vis.hitl.pending()[0]
        model = vis.Model.list()[0]
        view = vis.View.open("Test")
        voice = vis.Voice.list()[0]
        expected = (
            council.timeline("child"),
            session.read(),
            attachment.read(),
            request.reply({"question": "answer"}),
            model.name,
            view.close(),
            view.title,
            voice.sample(),
            voice.engine,
        )

    async def run():
        backend = Backend()
        with bind(Binding(backend, "async", session_id="session")):
            space = await aio.Space.get("space")
            council = await space.council()
            assert (await aio.Council()).id == council.id
            session = (await aio.Session.list())["sessions"][0]
            attachment = (await aio.Attachment.list(session=session))[0]
            request = (await aio.hitl.pending())[0]
            model = (await aio.Model.list())[0]
            view = await aio.View.open("Test")
            voice = (await aio.Voice.list())[0]
            actual = (
                await council.timeline("child"),
                await session.read(),
                await attachment.read(),
                await request.reply({"question": "answer"}),
                model.name,
                await view.close(),
                view.title,
                await voice.sample(),
                voice.engine,
            )
            assert actual == expected
            assert type(council) is aio.Council
            assert type(request) is aio.InputRequest
        assert backend.calls == sync.calls

    asyncio.run(run())


def test_shell_starts_on_construction_and_async_handle_waits():
    sync = Backend()
    with bind(Binding(sync, "sync", session_id="session")):
        shell = vis.Shell("echo ok")
        assert shell.id == "shell"
        assert shell.poll() is None
        assert shell.wait().out == "ok"
        assert shell.stop()["status"] == "done"

    async def run():
        backend = Backend()
        with bind(Binding(backend, "async", session_id="session")):
            shell = aio.Shell("echo ok")
            await asyncio.sleep(0)
            assert backend.calls[0][0] == "Shell"
            assert shell.id == "shell"
            assert await shell.poll() is None
            assert (await shell).out == "ok"
            assert (await shell.stop())["status"] == "done"
        assert backend.calls == sync.calls

    asyncio.run(run())


def test_entity_keeps_its_binding_but_cannot_cross_into_another_client():
    backend = Backend()
    with bind(Binding(backend, "sync", session_id="session")):
        session = vis.Session.list()["sessions"][0]
    assert session.read().title == "Saved"

    other = Backend()
    with bind(Binding(other, "sync", session_id="other")):
        with pytest.raises(errors.WrongClient):
            vis.Attachment.list(session=session)
        with pytest.raises(errors.WrongClient):
            session.read()
    assert not other.calls
