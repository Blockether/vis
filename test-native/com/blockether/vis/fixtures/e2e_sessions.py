"""Phase 8 fixture for #405: extension calls into vis.council and vis.sessions."""

import concurrent.futures
import dataclasses
import hashlib
import threading
import time

import blockether.vis.extension as vis
from blockether.vis.engine import GatewayError


def _settled(child):
    concurrent.futures.wait([child], timeout=240)
    return child.result()


def _record(value):
    return dataclasses.asdict(value)


def _refusal(call):
    try:
        call()
    except GatewayError as error:
        return {"refused": True, "code": error.code, "status": error.status}
    except RuntimeError as error:
        return {"refused": True, "code": type(error).__name__, "message": str(error)}
    return {"refused": False}


def _session_ids():
    return {row["id"] for row in vis.sessions.list(include_empty="true")["sessions"]}


def _child_count():
    """Read the number of children reported for the bound session."""
    return vis.sessions.handle(vis.session.id).read()["team"]["total"]


def _render(*, result, error, **_):
    return vis.ActivityPresentation("E2E sessions", str(error) if error else "Done")


def _activity(label, slow=True):
    return vis.Activity(label=label, show_start=slow, render=_render)


class Sessions:
    """Session and Council calls that the Phase 8 scenarios make."""

    @vis.extension.method(tag="mutation", activity=_activity("Spawn children"))
    def spawn(
        self,
        task: str,
        key: str | None = None,
        repeat: int = 1,
        iterations: int | None = None,
    ) -> dict:
        """Spawn one child `repeat` times with the same input, as a host retry does."""
        ids = [
            vis.council.spawn(task, key=key, iteration_budget=iterations).session_id
            for _ in range(repeat)
        ]
        return {"ids": ids, "child_count": _child_count()}

    @vis.extension.method(tag="mutation", activity=_activity("Run a child"))
    def run_child(self, task: str, first: str) -> dict:
        """Read a keyed child and wait for a separate Task."""
        (child,) = vis.council.run([task])
        record = _settled(child)
        deadline = time.monotonic() + 30
        while True:
            status = vis.sessions.handle(first).read()["agent"]["status"]
            if status == "completed" or time.monotonic() >= deadline:
                return {
                    "child_count": _child_count(),
                    "statuses": sorted([status, record.status]),
                }
            time.sleep(0.1)

    @vis.extension.method(
        tag="mutation", activity=_activity("Extend a child", slow=False)
    )
    def extend(self, session_id: str, iterations: int) -> dict:
        """Give a child more iterations."""
        return _record(vis.council.extend(session_id, iterations))

    @vis.extension.method(tag="mutation", activity=_activity("Resume a child"))
    def resume(self, session_id: str, task: str) -> dict:
        """Give a finished child a follow-up task and wait for it."""
        (child,) = vis.council.run([{"child": session_id, "task": task}])
        return _record(_settled(child))

    @vis.extension.method(
        tag="mutation", activity=_activity("Deny a request", slow=False)
    )
    def deny(self, session_id: str, reason: str) -> dict:
        """Refuse the open request of a child."""
        return _record(vis.council.deny(session_id, reason))

    @vis.extension.method(activity=_activity("Spawn from a thread", slow=False))
    def thread_spawn(self, task: str) -> dict:
        """Spawn from a thread that the extension created; the host must refuse it."""
        out = {}

        def work():
            out.update(_refusal(lambda: vis.council.spawn(task)))

        thread = threading.Thread(target=work)
        thread.start()
        thread.join(60)
        out["child_count"] = _child_count()
        return out

    @vis.extension.method(tag="mutation", activity=_activity("Run a session"))
    def run(self, request: str) -> dict:
        """Run one turn in a new independent session."""
        before = _session_ids()
        turn = vis.sessions.create().run(request)
        created = sorted(_session_ids() - before)
        info = vis.sessions.handle(created[0]).read() if len(created) == 1 else {}
        return {
            "created": created,
            "status": turn.get("status"),
            "origin": info.get("origin"),
            "parent_id": info.get("parent_id"),
        }

    @vis.extension.method(activity=_activity("Read settings", slow=False))
    def settings(self) -> dict:
        """Call a route that extensions cannot use."""
        return _refusal(lambda: vis._host_layer().routes.get_settings())

    @vis.extension.method(activity=_activity("Change another session", slow=False))
    def mutate(self, session_id: str) -> dict:
        """Send a turn to a session that this extension did not create."""
        return _refusal(lambda: vis.sessions.handle(session_id).send("Say hello."))

    @vis.extension.method(activity=_activity("Export a session"))
    def export(self, path: str, session_id: str | None = None) -> dict:
        """Write a snapshot of a session to `path` and return its summary."""
        data = vis.sessions.handle(session_id).export()
        with open(path, "wb") as out:
            out.write(data)
        return {"bytes": len(data), "sha": hashlib.sha256(data).hexdigest()}

    @vis.extension.method(tag="mutation", activity=_activity("Restore a session"))
    def restore(self, path: str, key: str | None = None) -> dict:
        """Restore a snapshot file and return the new session id."""
        with open(path, "rb") as source:
            session = vis.sessions.restore(source.read(), key=key)
        return {"session_id": session.id}

    @vis.extension.method(activity=_activity("List models", slow=False))
    def models(self) -> list:
        """Return the model catalog that extensions see."""
        return [
            {"provider": m.provider, "name": m.name, "is_available": m.is_available}
            for m in vis.models.list()
        ]


vis.extension.register(
    vis.Extension(
        name="e2e-sessions",
        alias="e2e",
        description="Phase 8 fixture for the session and Council API",
        symbols=[vis.Symbol(Sessions(), name="e2e")],
    )
)
