"""Map SDK operation arguments to gateway requests."""

from __future__ import annotations

import asyncio
import base64
import inspect
import json
import math
import mimetypes
import os
import subprocess
import threading
import time
import uuid
from collections.abc import (
    AsyncGenerator,
    AsyncIterator,
    Awaitable,
    Generator,
    Iterable,
    Iterator,
    Mapping,
)
from concurrent.futures import CancelledError
from contextlib import aclosing, closing, contextmanager
from contextvars import ContextVar
from functools import cache, partial
from os import PathLike
from pathlib import Path
from typing import TYPE_CHECKING, Literal, NamedTuple, TypeVar, cast, overload

from blockether.vis import _binding, _records, errors
from blockether.vis._backend._streams import _Replay
from blockether.vis._backend._transport import (
    _OPERATIONS,
    CallOptions,
    Event,
    JobEvent,
    PathParams,
    QueryParams,
    QueryValue,
    Response,
    SessionOptions,
    _decode_route,
    _field,
)
from blockether.vis._binding import Binding
from blockether.vis._contracts import definition
from blockether.vis._ops import table
from blockether.vis._wire import FrozenObject, JSONObject, OpenObject, apply, to_wire

if TYPE_CHECKING:
    from blockether.vis import Space
    from blockether.vis import _types_generated as _types
    from blockether.vis._agent import AsyncTurn, Turn
    from blockether.vis._backend import Args
    from blockether.vis._backend._route_methods import AsyncRoutes, Routes
    from blockether.vis._backend._transport_types import SoundSettings
    from blockether.vis._backend.gateway import GatewayBackend
    from blockether.vis._client import _ViewStop
    from blockether.vis._entities._rows import (
        ArtifactRow,
        PublicationLabels,
        PublicationRow,
        UploadRow,
        VoiceRow,
    )
    from blockether.vis._entities.council import CouncilData
    from blockether.vis._entities.view import _Data, _EventRelay
    from blockether.vis._types_generated import SdkOperation
    from blockether.vis.speech import _AudioRow, _TranscriptRow
    from pydantic import BaseModel


_task_reader: ContextVar[bool] = ContextVar("vis_task_reader", default=False)
_T = TypeVar("_T")
_Reply = TypeVar("_Reply")
# A new request gets the same answer, so the stream ends with it.
_REFUSALS = (errors.ProtocolError, errors.GatewayError, errors.PermissionDenied)
_TURN_WAIT_MAX_MS = definition("gateway", "owner_turn_wait_ms")["maximum"]


def _is_owner_turn_wait(method: str, route: str, query: QueryParams) -> bool:
    return (
        method == "GET"
        and route == "/v1/sessions/:sid/turns/:tid"
        and "owner_wait_ms" in query
    )


def _query_values(fields: OpenObject) -> dict[str, QueryValue]:
    """The arguments of an operation as query values. A flag is `true` or `false`."""
    return {
        key: str(item).lower()
        if type(item) is bool
        else item
        if item is None or isinstance(item, (str, int, float))
        else str(item)
        for key, item in fields.items()
    }


class RouteRequest(NamedTuple):
    """One request to a route of the gateway."""

    method: str
    path: str
    path_params: PathParams
    query: QueryParams
    body: object

    @property
    def fields(self) -> OpenObject:
        """The body of a request that sends an object."""
        return cast("OpenObject", self.body)

    @property
    def audio(self) -> str | Path | bytes:
        """The body of a request that sends a recording: its bytes or its file."""
        return cast("str | Path | bytes", self.body)


@cache
def _entries() -> dict[str, SdkOperation]:
    return {op["id"]: op for op in table()["operations"]}


class RouteDispatch:
    """Resolve the primary request of an operation from the shared table."""

    @staticmethod
    def operation(op_id: str) -> SdkOperation:
        try:
            return _entries()[op_id]
        except KeyError:
            raise errors.VisError(f"unknown SDK operation: {op_id}") from None

    def require(self, op_id: str, args: Args, binding: Binding) -> RouteRequest:
        route = self.resolve(op_id, args, binding)
        if route is None:
            raise errors.ProtocolError(f"missing gateway route for {op_id}")
        return route

    def resolve(self, op_id: str, args: Args, binding: Binding) -> RouteRequest | None:
        op = self.operation(op_id)
        if (route := op["route"]) is None:
            return None
        method, path = route.split(" ", 1)
        values = {**op.get("defaults", {}), **args}
        if op_id == "Council":
            space = args["space"]
            values["space_id"] = None if space is None else _space_id(space, binding)
        if op_id in {
            "Council.get",
            "Council.members",
            "Council.publish",
            "Council.read",
            "Council.threads",
            "Council.wake",
        }:
            council = args["self"]
            if (failure := council.get("_binding_error")) is not None:
                raise errors.GatewayError(*failure)
            names_entry = any(
                args.get(key) is not None
                for key in ("entry_id", "thread_id", "reply_to")
            )
            # A thread keeps its log, so the gateway finds the log from the entry.
            is_open = council.get("_is_implied") and names_entry
            values["space_id"] = None if is_open else council.get("space_id")
            if op_id == "Council.publish":
                values["activation_id"] = council.get("activation_id")
                if args["reply_required"] is False:
                    values["reply_required"] = None
        if (
            op_id in {"Council.publish", "Council.wake"}
            and args["idempotency_key"] is None
        ):
            values["idempotency_key"] = str(uuid.uuid4())
        if op_id == "Shell.wait":
            values["wait_ms"] = (
                0  # The waiter updates this before it sends each request.
            )
        if op_id in {"Voice.update", "Voice.delete", "Voice.sample"}:
            values["engine"] = args["engine"] or args["self"]["engine"]
        if op_id == "Setting.get":
            setting = args["self"]
            scope = setting.get("scope")
            if scope is None:
                scope = "session" if binding.session_id is not None else "global"
            if scope == "session":
                query = {
                    "scope": "session",
                    "target_id": _binding.session_id(binding),
                    "ids": setting["name"],
                }
            elif scope == "global":
                query = {"global_ids": setting["name"]}
            else:
                raise errors.VisError(f"Setting.get cannot select a {scope} target")
            return RouteRequest(method, path, {}, query, None)
        if op_id.startswith("sounds."):
            # The planner chooses the setting IDs and values from the current rows.
            return RouteRequest(
                method,
                path,
                {key: cast(str, values[source]) for key, source in op["path"].items()},
                {},
                None,
            )
        rename = op.get("rename", {})
        keep_null = set(op.get("keep_null", ()))
        expand = set(op.get("expand", ()))

        def value(source: str) -> object:
            if source == "owner":
                return _binding.owner(binding)
            if source in values and not (
                source == "session" and values[source] is None
            ):
                return values[source]
            if source == "session":
                return _binding.session_id(binding)
            if source.startswith("self."):
                _, field = source.split(".", 1)
                entity = args.get("self", {})
                if field in entity:
                    return entity[field]
                if field == "session_id":
                    return _binding.session_id(binding)
            raise errors.VisError(f"{op_id}: no value for {source}")

        def fields(sources: list[str]) -> OpenObject:
            # Explicit fields win over expanded keyword arguments.
            result: OpenObject = {}
            for source in sources:
                if source in expand and (items := value(source)) is not None:
                    if not isinstance(items, Mapping):
                        raise errors.VisError(f"{op_id}: {source} must be a mapping")
                    result.update(items)
            for source in sources:
                if source in expand:
                    continue
                if (
                    source == "session"
                    and values.get(source) is None
                    and binding.session_id is None
                ):
                    continue
                item = value(source)
                if item is not None or source in keep_null:
                    result[rename.get(source, source)] = item
            return result

        if op_id == "Session.goal":
            from blockether.vis._contracts import definition

            rules = definition("gateway", "session_goal")["properties"]
            objective = args["objective"]
            if not isinstance(objective, str):
                raise ValueError("goal objective must be text")
            objective = objective.strip()
            budget = args.get("iteration_budget")
            if (
                not rules["objective"]["minLength"]
                <= len(objective)
                <= rules["objective"]["maxLength"]
            ):
                raise ValueError("invalid goal objective length")
            if budget is not None and (
                type(budget) is not int
                or not rules["iteration_budget"]["minimum"]
                <= budget
                <= rules["iteration_budget"]["maximum"]
            ):
                raise ValueError("invalid goal iteration budget")
            if "token_budget" in args.get("options", {}):
                raise TypeError("use iteration_budget, not token_budget")
            budget_flag = f"--budget {budget} " if budget is not None else ""
            values["request"] = f"/goal {budget_flag}-- {objective}"
        if op_id in {"Session.add_space", "Session.remove_space"}:
            values["space"] = _space_id(values["space"], binding)
        if op_id == "Session.create" and values.get("spaces") is not None:
            if isinstance(values["spaces"], str):
                raise TypeError("spaces must be a list of Spaces or space IDs")
            values["spaces"] = [_space_id(item, binding) for item in values["spaces"]]
        if op_id in {"machine.set_name", "machine.set_agent_name"}:
            name = values["name"]
            if op_id == "machine.set_name":
                if not isinstance(name, str):
                    raise TypeError("a machine name must be text or None")
                if not name.strip():
                    raise ValueError("machine name must not be blank; use clear()")
            else:
                if not isinstance(name, str):
                    raise TypeError("an agent name must be text")
                if values["locked"] is not None and type(values["locked"]) is not bool:
                    raise TypeError("locked must be True, False or None")
            values["name"] = name.strip()
        if op_id == "Space.delete":
            values["sessions"] = "delete" if args["delete_sessions"] else "detach"
        if op_id == "Shell.wait":
            values["wait_ms"] = None
        if op_id == "Session.list" and args.get("search") is not None:
            return RouteRequest(
                method,
                "/v1/sessions/actions/search",
                {},
                {**_query_values(fields(op["query"])), "q": args["search"]},
                None,
            )
        if op_id == "Session.transcript" and args.get("format", "json") != "json":
            fmt = args["format"]
            if fmt not in {"md", "html"}:
                raise ValueError("transcript format must be json, md or html")
            path += "." + fmt
        global_view = op_id.startswith("View.") and (
            args.get("placement") == "global"
            and op_id == "View.open"
            or op_id == "View.attach"
            and isinstance(args.get("app"), Mapping)
            and args["app"].get("scope") == "global"
            or args.get("scope") == "global"
            or args.get("self", {}).get("placement") == "global"
            or args.get("session") is None
            and binding.session_id is None
            and op_id in {"View.attach", "View.get"}
        )
        if global_view:
            path = next(
                item.split(" ", 1)[1]
                for item in op.get("related_routes", ())
                if item.startswith(method + " /v1/views/live")
            )
        path_params = {
            key: cast(str, value(source))
            for key, source in op["path"].items()
            if not (global_view and key == "sid")
        }
        named: OpenObject = {}
        body: object = None
        if "body_value" in op:
            body = value(op["body_value"])
        elif op["body"] is not None:
            body = named = fields(op["body"])
        if op_id == "Voice.create" and (
            not isinstance(args["name"], str) or not args["name"].strip()
        ):
            raise ValueError("name must not be blank")
        if op_id == "Voice.update":
            from blockether.vis._entities.voice import _UNSET

            body = {key: item for key, item in named.items() if item is not _UNSET}
            if not body:
                raise ValueError("give name, language or transcript")
        if op_id == "brand.set":
            from blockether.vis._contracts import validate

            body = validate("gateway", "web_brand", to_wire(body))
        if op_id.startswith("notify."):
            if args.get("scope") == "session" and binding.session_id is None:
                raise ValueError(
                    'scope="session" needs a session; use scope="global" outside a session'
                )
        if op_id.startswith("fs."):
            for key in ("path", "src", "dst"):
                if key in named:
                    named[key] = os.fspath(cast("str | PathLike[str]", named[key]))
            if op_id == "fs.write" and isinstance(data := named["data"], bytes):
                named["data"] = base64.b64encode(data).decode("ascii")
                named["encoding"] = "base64"
        if op_id in {"Session.send", "Session.run", "Session.goal"}:
            key = named.get("idempotency_key") or str(uuid.uuid4())
            named["idempotency_key"] = key
        if op_id in {"Council.publish", "Council.wake"}:
            from blockether.vis._contracts import validate

            validate("council", op_id.split(".", 1)[1], body)
        if op_id == "hitl.ask":
            if "timeout_ms" in named:
                raise TypeError("hitl.ask takes timeout=<seconds>, not timeout_ms")
            seconds = named.pop("timeout", None)
            if seconds is not None:
                if (
                    (type(seconds) is not int and type(seconds) is not float)
                    or not math.isfinite(seconds)
                    or seconds < 0
                ):
                    raise ValueError(
                        "timeout must be a finite nonnegative number of seconds"
                    )
                named["timeout_ms"] = math.ceil(seconds * 1000)
        if (
            op_id.startswith("View.")
            and "validators" in args
            and isinstance(body, dict)
        ):
            body["validators"] = args["validators"]
        query = _query_values(fields(op["query"]))
        if (include := _SESSION_READ_INCLUDES.get(op_id)) and not global_view:
            query = {"include": include, **query}
        if op_id == "View.list" and query.get("archived") == "false":
            query.pop("archived")
        if op_id == "Shell.attach":
            query.pop("is_jailed", None)
        if op_id == "speech.model" and args["prepare"]:
            method = "POST"
        return RouteRequest(method, path, path_params, query, body)


_SESSION_READ_INCLUDES = {
    "Session.model": "model",
    "View.list": "live_views",
    "hitl.pending": "input_views",
    "keybindings.list": "keybindings",
}


@overload
def _response_field(op: str, raw: object, key: str) -> object: ...


@overload
def _response_field(op: str, raw: object, key: str, kind: type[_T]) -> _T: ...


def _response_field(op: str, raw: object, key: str, kind: type = object) -> object:
    """A field of an answer, of the type `kind`. Raise `ProtocolError` for another one."""
    if not isinstance(raw, Mapping) or key not in raw:
        raise errors.ProtocolError(f"{op}: missing response field {key}")
    value = raw[key]
    if not isinstance(value, kind):
        raise errors.ProtocolError(f"{op}: invalid response field {key}")
    return value


def _space_id(space: object, binding: Binding) -> str:
    if isinstance(space, str):
        return space
    handle = cast("Space", space)
    if handle._backend is not binding.backend:
        raise errors.WrongClient("this Space belongs to another client")
    return handle.id


def _find_space(raw: object, name: str | None) -> _types.SpaceRecord | None:
    rows: list[_types.SpaceRecord] = _field(raw, "spaces", list)
    return next((row for row in rows if row.get("name") == name), None)


def _turn_selectors(turns: object) -> list[object]:
    if isinstance(turns, str) or not isinstance(turns, Iterable):
        turns = [turns]
    return [getattr(turn, "id", turn) for turn in turns]


def _artifact_args(args: Args, turns: list[object], history: object) -> Args:
    from blockether.vis._backend._transport import _field

    ids = set()
    for turn in turns:
        if isinstance(turn, str):
            ids.add(turn)
        elif type(turn) is int:
            ids.add(_field(_field(history, "turns", list)[turn], "turn_id", str))
        else:
            raise TypeError("a turn must be a Turn, a turn ID or an integer index")
    return {**args, "turns": ids}


def _uploaded(op: str, route: RouteRequest, raw: object) -> UploadRow:
    _response_field(op, raw, "upload_id")
    return {
        **cast("_types.Upload", raw),
        "session_id": route.path_params["sid"],
        "filename": cast(str, route.query["filename"]),
        "media_type": cast(str, route.query["media_type"]),
    }


def _artifacts(
    op: str, raw: object, args: Args, sid: str
) -> ArtifactRow | list[ArtifactRow]:
    found: list[_types.SessionArtifactRow] = _response_field(op, raw, "artifacts", list)
    rows: list[ArtifactRow] = [{"session_id": sid, **row} for row in found]
    if op == "Attachment.list":
        if (name := args["name"]) is not None:
            rows = [row for row in rows if row.get("filename") == name]
        if (turn_ids := args["turns"]) is not None:
            rows = [
                row for row in rows if row.get("turn_id") in cast("set[str]", turn_ids)
            ]
        return rows
    from blockether.vis._attachments import _attachment_target

    target = args["target"]
    wanted, version = _attachment_target("get_attachment", target, args["version"])
    if type(target) is int:
        exact = rows[target] if -len(rows) <= target < len(rows) else None
    else:
        exact = next((row for row in rows if row.get("attachment_id") == wanted), None)
    if exact is not None:
        if version is None or version == (exact.get("version") or 1):
            return exact
    elif type(target) is not int:
        versions = sorted(
            (row for row in rows if row.get("filename") == wanted),
            key=lambda row: row.get("version") or 1,
        )
        if version is None and versions:
            return versions[-1]
        if version is not None and -len(versions) <= version < 0:
            return versions[version]
        for row in versions:
            if version == (row.get("version") or 1):
                return row
    raise errors.GatewayError(404, "attachment-not-found")


def _voices(op: str, raw: object) -> list[VoiceRow]:
    engine = _field(_response_field(op, raw, "engine"), "id", str)
    voices: list[_types.CapabilitySpeechVoice] = _field(raw, "voices", list)
    return [{"engine": engine, **voice} for voice in voices]


def _saved_voice(op: str, raw: object) -> VoiceRow:
    engine = _field(_response_field(op, raw, "engine"), "id", str)
    voice = cast("_types.CapabilitySpeechVoice", _field(raw, "voice", dict))
    return {"engine": engine, **voice}


def _batch_setting(raw: object, ident: str, token: str | None) -> _types.Setting:
    from blockether.vis._backend.gateway import check_status

    row = _field(_field(raw, "items", dict), ident, dict)
    if "error" in row:
        status = _field(row, "status", int)
        if not 400 <= status <= 599:
            raise errors.ProtocolError("invalid status for a settings item error")
        check_status(status, json.dumps({"error": row["error"]}).encode(), token)
    return cast("_types.Setting", _field(row, "setting", dict))


def _result(
    op: str, raw: object, args: Args, route: RouteRequest, token: str | None
) -> object:
    if (include := _SESSION_READ_INCLUDES.get(op)) and "sid" in route.path_params:
        raw = _response_field(
            op, raw, "model_settings" if include == "model" else include
        )
    if op in {"Setting.get", "machine.agent_name", "machine.name"}:
        ident = cast(str, route.query.get("ids") or route.query["global_ids"])
        raw = _batch_setting(raw, ident, token)
    if op == "Council" and isinstance(raw, Mapping):
        session_id = route.path_params["sid"]
        if "_binding_error" in raw:
            return {"session_id": session_id, **raw}
        spaces: list[str] = _response_field(op, raw, "space_ids", list)
        named = route.query.get("space_id")
        only = spaces[0] if len(spaces) == 1 else None
        return {
            "session_id": session_id,
            "activation_id": raw.get("activation_id"),
            "space_id": named or only,
            "_is_implied": named is None,
        }
    if op in {"Model.list", "Model.limits"}:
        from blockether.vis._contracts import validate

        if op == "Model.list":
            models = _response_field(op, raw, "models")
            return [
                row
                for row in validate("provider", "models", models)
                if (args["provider"] is None or row["provider"] == args["provider"])
                and (
                    args["is_available"] is None
                    or row["is_available"] is args["is_available"]
                )
            ]
        return validate("provider", "report", _response_field(op, raw, "report"))
    if op in {"Attachment.get", "Attachment.list"}:
        return _artifacts(op, raw, args, route.path_params["sid"])
    if op == "Attachment.upload":
        return _uploaded(op, route, raw)
    if op in {"Voice.get", "Voice.list"}:
        voices = _voices(op, raw)
        if op == "Voice.list":
            return voices
        for row in voices:
            if row["id"] == args["id"]:
                return row
        raise errors.GatewayError(404, "voice-not-found")
    if op in {"Voice.create", "Voice.update"}:
        return _saved_voice(op, raw)
    if op == "Space.get":
        known: list[_types.SpaceRecord] = _response_field(op, raw, "spaces", list)
        for space in known:
            if space.get("id") == args["id"]:
                return space
        raise errors.GatewayError(404, "space-not-found")
    if op == "View.list":
        return [
            _view_data(route, _view_record(view, "live_view"))
            for view in _response_field(op, raw, "views", list)
        ]
    if op == "View.get":
        view = _response_field(op, raw, "view")
        return _view_data(route, _view_record(view, "live_view"))
    if op == "hitl.pending":
        return [
            {**_view_record(row, "input_view"), "session_id": route.path_params["sid"]}
            for row in _response_field(op, raw, "requests", list)
        ]
    if op == "Setting.get":
        return cast("_types.Setting", raw).get("value", args["self"]["default"])
    if op in {"machine.agent_name", "machine.set_agent_name"}:
        name = (
            raw.get("value")
            if isinstance(raw, dict) and raw.get("id") == "agent_name"
            else None
        )
        if not isinstance(name, str) or not name.strip():
            raise errors.ProtocolError("invalid agent_name setting answer")
        return name.strip()
    if op in {"machine.name", "machine.set_name", "machine.clear_name"}:
        if not isinstance(raw, dict) or raw.get("id") != "machine_name":
            raise errors.ProtocolError("invalid machine_name setting answer")
        name = raw.get("value")
        if name is not None and not isinstance(name, str):
            raise errors.ProtocolError("invalid machine_name setting answer")
        return (name or "").strip() or None
    if op.startswith("notify."):
        return None
    key = {
        "events.publish": "delivered",
        "keybindings.list": "keybindings",
        "Session.list_runtimes": "runtimes",
    }.get(op)
    if op == "secrets.list":
        return _response_field(op, raw, "secrets")
    if op.startswith(("fs.", "state.", "secrets.")):
        key = "value"
    if key is None:
        return raw
    if op == "fs.read":
        return base64.b64decode(_response_field(op, raw, key, str), validate=True)
    if op == "state.items":
        return list(_response_field(op, raw, key, dict).items())
    if op == "state.keys":
        return list(_response_field(op, raw, key, dict))
    value = _response_field(op, raw, key)
    if op == "state.get" and not _response_field(op, raw, "found"):
        return args.get("default")
    return value


def _wait_interval(deadline: float | None) -> int:
    if deadline is None:
        return 1000
    return max(0, min(1000, int((deadline - time.monotonic()) * 1000)))


def _watch_timeout(op: str, args: Args) -> float | None:
    """The time limit of a request that waits: the wait and ten seconds to answer."""
    return args["wait_ms"] / 1000 + 10 if op == "View._watch_result" else None


def _input_route(route: RouteRequest, raw: object) -> RouteRequest:
    return RouteRequest(
        "GET",
        route.path + "/:view-id",
        {
            **route.path_params,
            "view-id": _response_field("hitl.ask", raw, "request_id", str),
        },
        {"wait_ms": _wait_interval(None)},
        None,
    )


def _shell_result(raw: object) -> _types.SdkShell | None:
    if _response_field("Shell.wait", raw, "status") == "running":
        return None
    return cast("_types.SdkShell", raw)


# One answer cannot hold a long text. A stream of more than 16 MB loses its middle,
# as in a session.
_TEXT_PART = 256 * 1024
_TEXT_HEAD, _TEXT_TAIL = 4_000_000, 12_000_000


def _stream_text(
    path: Mapping[str, str], stream: Literal["stdout", "stderr"]
) -> Generator[RouteRequest, _types.ShellText, str]:
    """Ask for the text of one stream in parts, and return all of it."""
    parts: list[str] = []
    offset, end = 0, None
    while end is None or offset < end:
        query = {"stream": stream, "offset": offset, "limit": _TEXT_PART}
        part = yield RouteRequest(
            "GET", "/v1/sessions/:sid/shell/:shell-id/output", path, query, None
        )
        parts.append(part["text"])
        if end is None:
            # A running process can write faster than this reads.
            end = part["size"]
        if part["next"] <= offset:
            break
        offset = part["next"]
        if _TEXT_HEAD <= offset < end - _TEXT_TAIL:
            tail = end - _TEXT_TAIL
            parts.append(
                f"\n… {(tail - offset) / 1e6:.1f} MB left out of the middle …\n"
            )
            offset = tail
    return "".join(parts)


def _whole_result(
    path: Mapping[str, str], raw: _types.SdkShell
) -> Generator[RouteRequest, _types.ShellText, _types.SdkShell]:
    """Return the result of an ended process with the whole text of each stream."""
    result = raw.copy()
    if result.pop("stdout_omitted_chars", 0):
        result["stdout"] = yield from _stream_text(path, "stdout")
    if result.pop("stderr_omitted_chars", 0):
        result["stderr"] = yield from _stream_text(path, "stderr")
    return result


def _signal(event: object) -> FrozenObject | None:
    if not isinstance(event, Mapping):
        raise errors.ProtocolError("invalid signal")
    event = (
        event.get("signal", event.get("data", event)) if "topic" not in event else event
    )
    if not isinstance(event, Mapping) or "topic" not in event:
        return None
    return event


_ROOT_OPS = {
    "context.session_root",
    "context.project_root",
    "context.vc_files",
}
_ACTIVITY_ROUTE = "/v1/sessions/:sid/client-calls/:call_id/activity"


def _session_root(op_id: str, root: str, local: bool) -> str | list[Path] | None:
    if op_id != "context.vc_files":
        return root
    if not local:
        return None
    try:
        files = subprocess.run(
            [
                "git",
                "-C",
                root,
                "ls-files",
                "-z",
                "--cached",
                "--others",
                "--exclude-standard",
            ],
            capture_output=True,
            check=True,
        ).stdout
    except (subprocess.CalledProcessError, FileNotFoundError):
        return None
    return [Path(os.fsdecode(item)) for item in files.split(b"\0") if item]


@overload
def _view_record(
    raw: object, definition: Literal["live_view"]
) -> _types.ViewLiveView: ...


@overload
def _view_record(
    raw: object, definition: Literal["input_view"]
) -> _types.ViewInputView: ...


def _view_record(
    raw: object, definition: Literal["live_view", "input_view"]
) -> _types.ViewLiveView | _types.ViewInputView:
    from blockether.vis._contracts import validate

    if isinstance(raw, dict):
        try:
            if definition == "live_view":
                return validate("view", "live_view", raw)
            return validate("view", "input_view", raw)
        except ValueError:
            pass
    raise errors.ProtocolError(f"invalid {definition.replace('_', ' ')} response")


def _view_data(route: RouteRequest, raw: object) -> _Data:
    if not isinstance(raw, dict):
        raise errors.ProtocolError("malformed view result")
    scope = "session" if "sid" in route.path_params else "global"
    row = {
        "session_id": route.path_params.get("sid"),
        "scope": scope,
        "placement": (route.fields or {}).get("placement", scope),
        **raw,
    }
    return cast("_Data", row)


def _run_turn(
    route: RouteRequest, args: Args
) -> Generator[tuple[RouteRequest, float], object, object]:
    from blockether.vis._backend._transport import _TURN_SETTLED_STATUSES, _duration
    from blockether.vis._structured import (
        _FIRST_TURN_ONLY,
        _ResponseContract,
        _turn_problem,
        final_answer,
    )

    timeout = _duration(args["timeout"])
    model = args.get("response_model")
    contract = (
        _ResponseContract(cast("type[BaseModel]", model)) if model is not None else None
    )
    model_name = model.__name__ if model is not None else ""
    corrections = args.get("max_corrections", 2)
    if contract is not None:
        if type(corrections) is not int:
            raise TypeError("max_corrections must be an integer")
        if corrections < 0:
            raise ValueError("max_corrections must not be negative")
        route = route._replace(
            body={**route.fields, "request": contract.request(args["request"])}
        )
    attempts = []
    deadline = time.monotonic() + timeout
    while True:
        receipt = yield route, max(0.001, deadline - time.monotonic())
        read = RouteRequest(
            "GET",
            "/v1/sessions/:sid/turns/:tid",
            {
                **route.path_params,
                "tid": _response_field("Session.run", receipt, "turn_id", str),
            },
            {},
            None,
        )
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise errors.VisTimeout("turn wait timed out; turn was not cancelled")
            wait_ms = min(_TURN_WAIT_MAX_MS, int(remaining * 1000))
            raw = yield read._replace(query={"wait_ms": wait_ms}), remaining
            if raw is None:
                continue
            if _response_field("Session.run", raw, "status") in _TURN_SETTLED_STATUSES:
                turn = cast("_types.TurnRecord", raw)
                break
        if contract is None:
            return turn
        if turn["status"] != "completed":
            attempts.append(
                {"turn": turn, "answer": None, "errors": [_turn_problem(turn)]}
            )
            raise errors.StructuredOutputError(
                f"{model_name} turn did not complete", attempts
            )
        answer = final_answer(turn)
        value, problems = contract.validate(answer)
        if problems is None:
            return value
        attempts.append({"turn": turn, "answer": answer, "errors": problems})
        if len(attempts) > corrections:
            raise errors.StructuredOutputError(
                f"{model_name} answer is invalid after {len(attempts)} attempt(s)",
                attempts,
            )
        if deadline <= time.monotonic():
            raise errors.StructuredOutputError(
                f"{model_name} answer is invalid and the timeout left no time for a correction",
                attempts,
            )
        followup = {
            key: value
            for key, value in route.fields.items()
            if key not in _FIRST_TURN_ONLY
        }
        route = route._replace(
            body={
                **followup,
                "request": contract.correction(problems),
                "idempotency_key": str(uuid.uuid4()),
            }
        )


def _raw_options(route: RouteRequest, timeout: float) -> CallOptions:
    options: CallOptions = {
        "path": route.path_params,
        "query": route.query,
        "timeout": timeout,
    }
    if isinstance(route.body, bytes):
        options["content"] = route.body
    else:
        options["body"] = route.body
    return options


def _speech_plan(
    op: str, route: RouteRequest, args: Args
) -> Generator[RouteRequest, Response | JobEvent, _AudioRow | _TranscriptRow]:
    from blockether.vis._backend._transport import _media_type

    speak = op == "speech.speak"
    direction = "speech" if speak else "voice"
    if speak:
        if not cast(str, args["text"]).strip():
            raise ValueError("text must not be blank")
        seed = args.get("seed")
        if seed is not None and not (type(seed) is int and 0 <= seed <= 2147483647):
            raise ValueError("seed must be an integer from 0 to 2147483647")

    def audio(response: Response, engine: str | None) -> _AudioRow:
        return {
            "content": response.content,
            "media_type": _media_type(response.headers),
            "engine": engine,
            "voice": args.get("voice"),
            "seed": args.get("seed"),
        }

    response = cast(Response, (yield route))
    if speak and response.status == 200:
        return audio(response, args.get("engine"))
    job: _types.VoiceJob = response.json()
    ident = _response_field(op, job, "id")
    if not isinstance(ident, str):
        raise errors.ProtocolError(f"{op}: invalid job id")
    read = RouteRequest(
        "GET", f"/v1/{direction}/jobs/:job-id", {"job-id": ident}, {}, None
    )
    if not _response_field(op, job, "is_done"):
        event = cast(JobEvent, (yield read._replace(path=read.path + "/events")))
        job = cast("_types.VoiceJob", {**event.data, "phase": event.phase})
    if job.get("phase") == "failed":
        raise errors.VisError(
            str(job.get("error") or f"{direction} job {ident} failed")
        )
    engine = job.get("engine") or args.get("engine")
    if speak:
        response = cast(Response, (yield read._replace(path=read.path + "/audio")))
        return audio(response, engine)
    return {
        "text": str(job.get("text") or ""),
        "engine": engine,
        "segments": [
            segment
            for segment in job.get("segments") or ()
            if isinstance(segment, dict)
        ],
    }


def _speech_replay(op: str, deadline: float) -> _Replay:
    event_op = (
        "speech.events" if op == "speech.speak" else "speech.transcription_events"
    )
    return _Replay(event_op, {"_deadline": deadline})


def _speech_remaining(deadline: float) -> float:
    remaining = deadline - time.monotonic()
    if remaining <= 0:
        raise errors.VisTimeout("speech job can still be running")
    return remaining


def _sound_plan(
    op: str, route: RouteRequest, args: Args, token: str | None
) -> Generator[RouteRequest, object, SoundSettings | bool]:
    from blockether.vis._backend._transport_types import (
        _ENABLED,
        _GLOBAL,
        _PRESETS,
        SLOTS,
        SoundPreset,
        _custom_wire,
        _find,
        _folded,
        _name,
        _read_sound_settings,
        _slot_value,
    )

    if op == "sounds.preview":
        slot = args["slot"]
        if slot not in SLOTS:
            raise ValueError(f"slot must be one of {', '.join(SLOTS)}")
        raw = yield route._replace(
            body={"slot": slot, "value": _slot_value(slot, args["value"])}
        )
        from blockether.vis._backend._transport import _field

        return _field(raw, "is_played", bool)
    read = RouteRequest(
        "GET", "/v1/settings", {}, {"global_ids": f"{_ENABLED},{_PRESETS}"}, None
    )

    def parse_settings(batch: object) -> SoundSettings:
        return _read_sound_settings(
            _batch_setting(batch, _ENABLED, token),
            _batch_setting(batch, _PRESETS, token),
        )

    current = parse_settings((yield read))
    if op == "sounds.get":
        return current
    active, custom = current.active, current.custom
    new_enabled = args.get("enabled")
    write_preset = False
    if op in {"sounds.set", "sounds.activate_preset"}:
        preset = args.get("preset", args.get("name"))
        if new_enabled is not None and type(new_enabled) is not bool:
            raise TypeError("enabled must be a bool")
        if preset is not None:
            choice = _find(current.presets, _name(preset))
            if choice is None:
                raise ValueError(f"no preset is called {preset.strip()}")
            active, write_preset = choice.name, True
    elif op == "sounds.save_preset":
        name = _name(args["name"])
        if type(args["activate"]) is not bool:
            raise TypeError("activate must be a bool")
        existing = _find(current.presets, name)
        if existing is not None and existing.is_builtin:
            raise ValueError(f"a built-in preset is already called {existing.name}")
        new = SoundPreset(
            name,
            finish=_slot_value("finish", args["finish"]),
            input=_slot_value("input", args["input"]),
            error=_slot_value("error", args["error"]),
        )
        custom = tuple(new if item is existing else item for item in custom) + (
            () if existing else (new,)
        )
        if (
            args["activate"]
            or existing is not None
            and _folded(active) == _folded(name)
        ):
            active = name
        write_preset = True
    elif op == "sounds.delete_preset":
        name = _name(args["name"])
        existing = _find(custom, name)
        if existing is None:
            raise ValueError(f"no saved preset is called {name}")
        custom = tuple(item for item in custom if item is not existing)
        if _folded(active) == _folded(existing.name):
            active = next(
                (item.name for item in current.presets if item.is_builtin), ""
            )
        write_preset = True
    if new_enabled is not None:
        yield route._replace(
            body={**_GLOBAL, "id": _ENABLED, "action": "value", "value": new_enabled}
        )
    if write_preset:
        yield route._replace(
            body={
                **_GLOBAL,
                "id": _PRESETS,
                "action": "value",
                "value": {
                    "active": active,
                    "custom": [_custom_wire(item) for item in custom],
                },
            }
        )
    if new_enabled is not None or write_preset:
        return parse_settings((yield read))
    return current


def _session_tool(
    args: Args, binding: Binding
) -> tuple[str, str, PathParams, QueryParams, _types.SessionToolRequest, None]:
    payload: _types.SessionToolRequest = {
        "name": cast(str, args["name"]),
        "args": cast("list[_types.JSONValue]", _records.tool_data(args["args"])),
        "kwargs": cast(
            "dict[str, _types.JSONValue]", _records.tool_data(args["kwargs"])
        ),
    }
    return (
        "POST",
        "/v1/sessions/:sid/tools",
        {"sid": _binding.session_id(binding)},
        {},
        payload,
        None,
    )


def _tool_result(raw: object) -> object:
    reply = cast("_types.ClientCallResult", raw)
    if reply["status"] == "failure":
        raise RuntimeError(reply["error"]["message"])
    return _records.callback_result(reply["result"])


def _callback_tool(args: Args, binding: Binding) -> object:
    call = _binding.call(binding)
    tool = call.get("_tools", {}).get(cast(str, args["name"]))
    if tool is None:
        raise LookupError(f"no script tool named {args['name']!r}")
    return _records.invoke(tool, args["args"], args["kwargs"])


async def _await_tool(value: Awaitable[object]) -> object:
    return await value


def _attachment_request(
    args: Args, binding: Binding
) -> tuple[RouteRequest, PublicationLabels, list[str]]:
    from blockether.vis import _outside
    from blockether.vis._attachments import (
        _attachment_audience,
        _attachment_caption,
        _attachment_source,
    )

    call = _binding.call(binding)
    if (attachments := call.get("_attachments")) is None:
        raise errors.NoCall("publishing an attachment needs a script callback")
    content, filename, _, _ = _attachment_source(
        args["source"], args["filename"], _outside
    )
    if not content:
        raise ValueError("attach: empty payload.")
    hint = mimetypes.guess_type(filename)[0]
    if content.startswith(b"%PDF-"):
        hint = "application/pdf"
    media_type = args["media_type"] or hint or "application/octet-stream"
    mime = media_type.partition(";")[0].strip().lower()
    viewer_document = mime in {"application/pdf", "text/html", "application/xhtml+xml"}
    audience = _attachment_audience(args["audience"])
    if viewer_document:
        if audience == "model":
            raise ValueError(
                "attach: documents require audience='user'; "
                "read_attachment(target) returns their bytes."
            )
        audience = "user"
    kind = (
        "doc" if viewer_document else "image" if mime.startswith("image/") else "file"
    )
    metadata: PublicationLabels = {
        "kind": args["kind"] or kind,
        "label": _attachment_caption(args["label"]),
        "audience": audience,
    }
    return (
        RouteRequest(
            "POST",
            "/v1/sessions/:sid/attachments",
            {"sid": _binding.session_id(binding)},
            {"filename": filename, "media_type": media_type},
            content,
        ),
        metadata,
        attachments,
    )


def _published(
    route: RouteRequest,
    raw: object,
    metadata: PublicationLabels,
    attachments: list[str],
) -> PublicationRow:
    row = _uploaded("Attachment.publish", route, raw)
    if not isinstance(row["upload_id"], str) or not row["upload_id"]:
        raise errors.ProtocolError("bad attachment upload id")
    attachments.append(row["upload_id"])
    return {**row, **metadata}


async def _as_frames(
    frames: Generator[object, None, None],
) -> AsyncGenerator[object, None]:
    with closing(frames):
        for frame in frames:
            yield frame


class RouteBackend:
    """Base backend for transports that accept gateway route requests."""

    _sdk_routes: Routes | AsyncRoutes
    _views: dict[str, tuple[_ViewStop, threading.Thread | asyncio.Task[None]]]
    _dispatch = RouteDispatch()
    _protocol_features: frozenset[str] | None = None
    _call_owned_task_observer = False
    _reconnect_streams = True

    def _view_route(
        self, op: str, route: RouteRequest, args: Args, binding: Binding
    ) -> RouteRequest:
        if op != "View.attach":
            return route
        if args.get("on_reload") is not None:
            raise TypeError(
                "on_reload is only for a plugin that Vis loads with a keyed app declaration"
            )
        from blockether.vis import _contracts

        app = args["app"]
        if not isinstance(app, Mapping):
            raise TypeError(
                "an app must be a ui.app declaration or an app attachment row"
            )
        if (
            app.get("media_type")
            == _contracts.definition("view", "app_attachment")["contentMediaType"]
        ):
            view_id = str(app.get("view_id") or "").strip()
            if not view_id:
                raise ValueError("this app attachment row has no view_id")
            return self._dispatch.require(
                "View.get",
                cast("Args", {"id": view_id, "session": args["session"]}),
                binding,
            )
        if app.get("placement") != "attachment":
            raise TypeError(
                "an app declaration needs placement 'attachment'; use ui.app"
            )
        body = dict(app)
        if "sid" not in route.path_params:
            if body.get("scope", "global") != "global":
                raise ValueError("this route opens only global apps")
            if not str(body.get("key") or "").strip():
                raise ValueError("a global app needs ui.app(..., key=...)")
            body.update(placement="global", scope="global")
        return route._replace(
            path=(
                "/v1/sessions/:sid/views/live"
                if "sid" in route.path_params
                else "/v1/views/live"
            ),
            body=body,
        )

    @staticmethod
    def _view_relay(
        route: RouteRequest, args: Args
    ) -> tuple[RouteRequest, _EventRelay]:
        from blockether.vis._entities.view import _EventRelay, _strip_validators

        validators = {}
        if route.body is not None:
            body = dict(route.fields)
            body.pop("flush_ms", None)
            nodes, validators = _strip_validators(
                cast("Iterable[object]", body["nodes"])
            )
            route = route._replace(
                body={**body, "nodes": nodes, "validators": list(validators)}
            )
        return route, _EventRelay(args["on_event"], validators)

    @staticmethod
    def _history_text_route(args: Args) -> RouteRequest:
        """One part of a history text handle; `Text.read()` asks for it."""
        query = {"ref": args["ref"], "from": args.get("from") or 0}
        return RouteRequest(
            "GET", "/v1/sessions/:sid/history/text", {"sid": args["sid"]}, query, None
        )

    @staticmethod
    def _view_verdict_route(args: Args) -> RouteRequest:
        view = args["self"]
        params = {"view-id": view["id"]}
        if view.get("placement") == "global":
            root = "/v1/views/live"
        else:
            root = "/v1/sessions/:sid/views/live"
            params["sid"] = cast(str, view["session_id"])
        return RouteRequest(
            "POST",
            root + "/:view-id/validated",
            params,
            {},
            {"request_id": args["request_id"], "errors": args["errors"]},
        )

    def _view_opened(
        self, route: RouteRequest, raw: object, args: Args, binding: Binding
    ) -> _Data:
        view = _view_data(route, raw)
        options: FrozenObject = args.get("options") or args.get("app") or {}
        if isinstance(flush_ms := options.get("flush_ms"), int):
            view["_flush_ms"] = flush_ms
        return view

    async def _aview_opened(
        self, route: RouteRequest, raw: object, args: Args, binding: Binding
    ) -> _Data:
        return self._view_opened(route, raw, args, binding)

    def _callback_sessions(
        self, method: str, route: str, options: CallOptions
    ) -> tuple[str, ...]:
        """Find callback owners for this request on the SDK calling thread."""
        if _is_owner_turn_wait(method, route, options.get("query") or {}):
            return ()
        if _task_reader.get() or route.startswith(
            (
                "/v1/sessions/:sid/client-calls",
                "/v1/sessions/:sid/client-plugins",
            )
        ):
            return ()
        sid = (options.get("path") or {}).get("sid")
        binding = _binding.current.get()
        if sid is None and binding is not None and binding.backend is self:
            sid = binding.session_id
        callbacks = getattr(self, "_client_extensions", {})
        if sid is not None and (entry := callbacks.get(sid)) is not None:
            entry._check_thread()
        thread = threading.get_ident()
        return tuple(
            owner
            for owner, entry in callbacks.items()
            if (sid is None or sid == owner) and entry._thread == thread
        )

    def _pump(self, session: str, pending: Response | None = None) -> None:
        """Deliver pending synchronous callbacks."""

    async def _apump(self, session: str, pending: Response | None = None) -> None:
        """Deliver pending asynchronous callbacks."""

    @staticmethod
    def _council_binding_error(op: str, error: errors.VisError) -> CouncilData:
        if op != "Council":
            raise error
        status, code = getattr(error, "status", 0), getattr(error, "code", None)
        if code in {"disabled", "space-not-found"}:
            return {"_binding_error": (status, code)}
        raise error

    def _council_result(self, op: str, route: RouteRequest, raw: object) -> object:
        from blockether.vis._entities._council_tasks import _run, _TaskOwner, _watch

        owner = _TaskOwner(self, route.path_params["sid"])
        if op == "Council.run":
            return _run(
                owner,
                raw,
                len(cast("list[object]", route.fields["tasks"])),
                is_async=self._call_owned_task_observer,
            )
        watch = _watch(owner, raw, is_async=self._call_owned_task_observer)
        if "value" in cast("_types.CouncilWatchTask", raw):
            watch._acknowledge()
        return watch

    async def _acouncil_result(
        self, op: str, route: RouteRequest, raw: object
    ) -> object:
        from blockether.vis._entities._council_tasks import (
            AsyncCouncilWatch,
            AsyncSubagentTask,
            _run,
            _TaskOwner,
            _watch,
        )

        owner = _TaskOwner(self, route.path_params["sid"])
        if op == "Council.run":
            return [
                AsyncSubagentTask(task, owner)
                for task in _run(
                    owner,
                    raw,
                    len(cast("list[object]", route.fields["tasks"])),
                    is_async=True,
                )
            ]
        watch = _watch(owner, raw, is_async=True)
        if "value" in cast("_types.CouncilWatchTask", raw):
            await watch._aacknowledge(owner)
        return AsyncCouncilWatch(watch, owner)

    def _answer(self, work: Generator[RouteRequest, _Reply, _T]) -> _T:
        """Send each request of ``work`` and return its result."""
        try:
            request = next(work)
            while True:
                raw = self._request(*request, None)
                request = work.send(cast("_Reply", raw))
        except StopIteration as done:
            return done.value

    async def _aanswer(self, work: Generator[RouteRequest, _Reply, _T]) -> _T:
        try:
            request = next(work)
            while True:
                raw = await self._arequest(*request, None)
                request = work.send(cast("_Reply", raw))
        except StopIteration as done:
            return done.value

    @staticmethod
    def _shell_text_work(
        args: Args,
    ) -> Generator[RouteRequest, _types.ShellText, str]:
        path = {"sid": args["session"], "shell-id": args["self"]["id"]}
        return _stream_text(path, args["stream"])

    def _shell_wait(
        self, route: RouteRequest, timeout: float | None
    ) -> _types.SdkShell:
        from blockether.vis._entities._council_tasks import _ShellReceipt, _TaskOwner

        owner = _TaskOwner(self, route.path_params["sid"])
        deadline = None if timeout is None else time.monotonic() + timeout
        with _ShellReceipt(
            owner, route.path_params["shell-id"], is_async=False
        ) as receipt:
            while True:
                wait_ms = _wait_interval(deadline)
                wait = route._replace(query={"wait_ms": wait_ms})
                try:
                    raw = self._request(*wait, None)
                except errors.GatewayError as error:
                    remaining = (
                        None
                        if deadline is None
                        else max(0, deadline - time.monotonic())
                    )
                    if (
                        error.status == 404
                        and error.code in {"shell-not-found", "task-not-found"}
                        and receipt.cancelled(remaining)
                    ):
                        raise CancelledError() from None
                    raise
                if (result := _shell_result(raw)) is not None:
                    return result
                if wait_ms == 0:
                    raise errors.VisTimeout("Shell.wait timed out")

    async def _ashell_wait(
        self, route: RouteRequest, timeout: float | None
    ) -> _types.SdkShell:
        from blockether.vis._entities._council_tasks import _ShellReceipt, _TaskOwner

        owner = _TaskOwner(self, route.path_params["sid"])
        deadline = None if timeout is None else time.monotonic() + timeout
        with _ShellReceipt(
            owner, route.path_params["shell-id"], is_async=True
        ) as receipt:
            while True:
                wait_ms = _wait_interval(deadline)
                wait = route._replace(query={"wait_ms": wait_ms})
                try:
                    raw = await self._arequest(*wait, None)
                except errors.GatewayError as error:
                    remaining = (
                        None
                        if deadline is None
                        else max(0, deadline - time.monotonic())
                    )
                    if (
                        error.status == 404
                        and error.code in {"shell-not-found", "task-not-found"}
                        and await receipt.acancelled(remaining)
                    ):
                        raise asyncio.CancelledError() from None
                    raise
                if (result := _shell_result(raw)) is not None:
                    return result
                if wait_ms == 0:
                    raise errors.VisTimeout("Shell.wait timed out")

    def _turn_handle(
        self, session_id: str, result: object, cursor: int, binding: Binding
    ) -> Turn | AsyncTurn:
        from blockether.vis._agent import _turn_handle

        return _turn_handle(self, session_id, result, cursor, binding)

    def _owner_turn_query(
        self, request: RouteRequest, timeout: float
    ) -> RouteRequest | None:
        if request.method != "GET" or "owner_turn_wait" not in (
            self._protocol_features or ()
        ):
            return None
        sid = request.path_params["sid"]
        extensions = getattr(self, "_client_extensions", {}).get(sid)
        if extensions is None or extensions._draining:
            return None
        extensions._check_thread()
        return request._replace(
            query={"owner_wait_ms": min(_TURN_WAIT_MAX_MS, int(timeout * 1000))}
        )

    def _turn_run(self, route: RouteRequest, args: Args) -> object:
        with closing(_run_turn(route, args)) as plan:
            request, timeout = next(plan)
            while True:
                wait = self._owner_turn_query(request, timeout)
                raw = self._request(*(wait or request), timeout)
                try:
                    request, timeout = plan.send(raw)
                except StopIteration as done:
                    return done.value

    async def _aturn_run(self, route: RouteRequest, args: Args) -> object:
        with closing(_run_turn(route, args)) as plan:
            request, timeout = next(plan)
            while True:
                wait = self._owner_turn_query(request, timeout)
                raw = await self._arequest(*(wait or request), timeout)
                try:
                    request, timeout = plan.send(raw)
                except StopIteration as done:
                    return done.value

    def _speech(self, op: str, route: RouteRequest, args: Args) -> object:
        from blockether.vis._backend._transport import _audio_bytes, _duration

        deadline = time.monotonic() + _duration(args["timeout"])
        if op == "speech.transcribe":
            route = route._replace(body=_audio_bytes(route.audio))
        with closing(_speech_plan(op, route, args)) as plan:
            request = next(plan)
            while True:
                if request.path.endswith("/events"):
                    with closing(
                        self._replay_stream(request, _speech_replay(op, deadline))
                    ) as events:
                        raw: Response | JobEvent | None = next(
                            (
                                event
                                for event in events
                                if isinstance(event, JobEvent) and event.is_done
                            ),
                            None,
                        )
                    if raw is None:
                        raise errors.ProtocolError(
                            f"{op}: job stream ended before the job"
                        )
                else:
                    raw = self.request(
                        request.method,
                        request.path,
                        **_raw_options(request, _speech_remaining(deadline)),
                    )
                try:
                    request = plan.send(raw)
                except StopIteration as done:
                    return done.value

    async def _aspeech(self, op: str, route: RouteRequest, args: Args) -> object:
        from blockether.vis._backend._transport import _audio_bytes, _duration

        deadline = time.monotonic() + _duration(args["timeout"])
        if op == "speech.transcribe" and not isinstance(route.body, bytes):
            route = route._replace(
                body=await asyncio.to_thread(_audio_bytes, route.audio)
            )
        with closing(_speech_plan(op, route, args)) as plan:
            request = next(plan)
            while True:
                if request.path.endswith("/events"):
                    raw: Response | JobEvent | None = None
                    async with aclosing(
                        self._areplay_stream(request, _speech_replay(op, deadline))
                    ) as events:
                        async for event in events:
                            if isinstance(event, JobEvent) and event.is_done:
                                raw = event
                                break
                    if raw is None:
                        raise errors.ProtocolError(
                            f"{op}: job stream ended before the job"
                        )
                else:
                    raw = await self.arequest(
                        request.method,
                        request.path,
                        **_raw_options(request, _speech_remaining(deadline)),
                    )
                try:
                    request = plan.send(raw)
                except StopIteration as done:
                    return done.value

    def _sound(self, op: str, route: RouteRequest, args: Args) -> object:
        with closing(
            _sound_plan(op, route, args, getattr(self, "_token", None))
        ) as plan:
            request = next(plan)
            while True:
                raw = self._request(*request, None)
                try:
                    request = plan.send(raw)
                except StopIteration as done:
                    return done.value

    async def _asound(self, op: str, route: RouteRequest, args: Args) -> object:
        with closing(
            _sound_plan(op, route, args, getattr(self, "_token", None))
        ) as plan:
            request = next(plan)
            while True:
                raw = await self._arequest(*request, None)
                try:
                    request = plan.send(raw)
                except StopIteration as done:
                    return done.value

    @staticmethod
    def _session_spaces(session: object, raw: object) -> list[_types.SpaceRecord]:
        spaces: list[_types.SpaceRecord] = _field(raw, "spaces", list)
        rows = {row["id"]: row for row in spaces}
        ids: list[str] = _field(session, "space_ids", list)
        return [rows[space_id] for space_id in ids if space_id in rows]

    def _space_lookup(self, binding: Binding) -> RouteRequest:
        args = cast("Args", {"archived": "include"})
        return self._dispatch.require("Space.list", args, binding)

    def _ensure_space(
        self, route: RouteRequest, args: Args, binding: Binding
    ) -> object:
        rows = self._request(*self._space_lookup(binding), None)
        found = _find_space(rows, args["name"])
        return self._request(*route, None) if found is None else found

    async def _aensure_space(
        self, route: RouteRequest, args: Args, binding: Binding
    ) -> object:
        rows = await self._arequest(*self._space_lookup(binding), None)
        found = _find_space(rows, args["name"])
        return await self._arequest(*route, None) if found is None else found

    def session_timeout(self, timeout: float | None) -> float | None:
        """Return the transport deadline for session creation."""
        return timeout

    def _view_watch_route(self, op: str, args: Args, binding: Binding) -> RouteRequest:
        route = self._dispatch.require("View.changed", args, binding)
        if op == "View._watch":
            return route
        method = "GET" if op == "View._watch_result" else "DELETE"
        return RouteRequest(
            method,
            route.path + "/:watch-id",
            {**route.path_params, "watch-id": args["watch_id"]},
            {"wait_ms": args["wait_ms"]} if method == "GET" else {},
            None,
        )

    @staticmethod
    @contextmanager
    def _watch_missing() -> Iterator[None]:
        try:
            yield
        except errors.GatewayError as error:
            if error.status == 404 and error.code == "not-found":
                raise errors.NotSupported(
                    "this gateway does not support View.changed()"
                ) from error
            raise

    @staticmethod
    def _require_runtime_selection(capabilities: object) -> None:
        if (
            not isinstance(capabilities, Mapping)
            or capabilities.get("session_runtime_selection") is not True
        ):
            raise errors.NotSupported(
                "this gateway does not support session runtime selection"
            )

    def call(self, op: str, args: Args, binding: Binding) -> object:
        if op in {"View._watch", "View._watch_result", "View._unwatch"}:
            with self._watch_missing():
                return self._request(
                    *self._view_watch_route(op, args, binding), _watch_timeout(op, args)
                )
        if op == "View._validated":
            return self._request(*self._view_verdict_route(args), None)
        if op == "Session._history_text":
            return self._request(*self._history_text_route(args), None)
        if op == "Shell._text":
            return self._answer(self._shell_text_work(args))
        if op == "Session.spaces":
            read = self._dispatch.require("Session.read", args, binding)
            session = self._request(*read, None)
            rows = self._request(*self._space_lookup(binding), None)
            return self._session_spaces(session, rows)
        route = self._dispatch.resolve(op, args, binding)
        if route is None:
            return self._local(op, args, binding)
        if op == "Space.ensure":
            return self._ensure_space(route, args, binding)
        timeout = args.get("timeout")
        if op == "Session.create":
            timeout = self.session_timeout(timeout)
            if args.get("runtime_id") not in {None, "python"}:
                self._require_runtime_selection(
                    self._request("GET", "/v1/capabilities", {}, {}, None, timeout)
                )
        if op.startswith("sounds."):
            return self._sound(op, route, args)
        if op in {"speech.speak", "speech.transcribe"}:
            return self._speech(op, route, args)
        if op == "Voice.create" and not isinstance(route.body, bytes):
            from blockether.vis._backend._transport import _audio_bytes

            route = route._replace(body=_audio_bytes(route.audio))
        if op == "Session.run":
            return self._turn_run(route, args)
        if op in {"Session.send", "Session.goal"}:
            result = self._request(*route, timeout)
            cursor = _field(result, "seq", int)
            return self._turn_handle(route.path_params["sid"], result, cursor, binding)
        if op in {"View.open", "View.attach"}:
            route = self._view_route(op, route, args, binding)
            route, relay = self._view_relay(route, args)
            args = {**args, "on_event": relay}
            result = self._view_opened(
                route, self._request(*route, timeout), args, binding
            )
            return {
                **result,
                "_event_relay": relay,
                "_is_pushed": hasattr(self, "_views") and relay.wants_events,
            }
        if op == "hitl.ask":
            wait = _input_route(route, self._request(*route, timeout))
            try:
                while True:
                    reply = self._request(*wait, timeout)
                    if (answer := _response_field(op, reply, "answer")) is not None:
                        return answer
            except (errors.VisTimeout, KeyboardInterrupt):
                cancel = wait._replace(method="DELETE", query={})
                try:
                    self._request(*cancel, timeout)
                except errors.VisError:
                    pass
                raise
        if op in {"Shell.wait", "Shell.poll"}:
            if op == "Shell.wait":
                ended = self._shell_wait(route, timeout)
            else:
                ended = _shell_result(self._request(*route, timeout))
            return ended and self._answer(_whole_result(route.path_params, ended))
        if op == "Attachment.list" and args["turns"] is not None:
            turns = _turn_selectors(args["turns"])
            history = (
                self._request(
                    "GET",
                    "/v1/sessions/:sid/turns",
                    route.path_params,
                    {},
                    None,
                    timeout,
                )
                if any(type(turn) is int for turn in turns)
                else None
            )
            args = _artifact_args(args, turns, history)
        try:
            raw = self._request(*route, timeout)
        except (errors.GatewayError, errors.PermissionDenied) as failure:
            raw = self._council_binding_error(op, failure)
        if op in {"Council.run", "Council.changed"}:
            return self._council_result(op, route, raw)
        result = _result(op, raw, args, route, getattr(self, "_token", None))
        if op in {"View.close", "View.archive"} and getattr(self, "_views", None):
            from blockether.vis._client import _close_view

            _close_view(
                cast("GatewayBackend", self),
                route.path_params["view-id"],
            )
        return result

    async def acall(self, op: str, args: Args, binding: Binding) -> object:
        if op in {"View._watch", "View._watch_result", "View._unwatch"}:
            with self._watch_missing():
                return await self._arequest(
                    *self._view_watch_route(op, args, binding), _watch_timeout(op, args)
                )
        if op == "View._validated":
            return await self._arequest(*self._view_verdict_route(args), None)
        if op == "Session._history_text":
            return await self._arequest(*self._history_text_route(args), None)
        if op == "Shell._text":
            return await self._aanswer(self._shell_text_work(args))
        if op == "Session.spaces":
            read = self._dispatch.require("Session.read", args, binding)
            session = await self._arequest(*read, None)
            rows = await self._arequest(*self._space_lookup(binding), None)
            return self._session_spaces(session, rows)
        route = self._dispatch.resolve(op, args, binding)
        if route is None:
            return await self._alocal(op, args, binding)
        if op == "Space.ensure":
            return await self._aensure_space(route, args, binding)
        timeout = args.get("timeout")
        if op == "Session.create":
            timeout = self.session_timeout(timeout)
            if args.get("runtime_id") not in {None, "python"}:
                self._require_runtime_selection(
                    await self._arequest(
                        "GET", "/v1/capabilities", {}, {}, None, timeout
                    )
                )
        if op.startswith("sounds."):
            return await self._asound(op, route, args)
        if op in {"speech.speak", "speech.transcribe"}:
            return await self._aspeech(op, route, args)
        if op == "Voice.create" and not isinstance(route.body, bytes):
            from blockether.vis._backend._transport import _audio_bytes

            route = route._replace(
                body=await asyncio.to_thread(_audio_bytes, route.audio)
            )
        if op == "Session.run":
            return await self._aturn_run(route, args)
        if op in {"Session.send", "Session.goal"}:
            result = await self._arequest(*route, timeout)
            cursor = _field(result, "seq", int)
            return self._turn_handle(route.path_params["sid"], result, cursor, binding)
        if op in {"View.open", "View.attach"}:
            route = self._view_route(op, route, args, binding)
            route, relay = self._view_relay(route, args)
            args = {**args, "on_event": relay}
            result = await self._aview_opened(
                route, await self._arequest(*route, timeout), args, binding
            )
            return {
                **result,
                "_event_relay": relay,
                "_is_pushed": hasattr(self, "_views") and relay.wants_events,
            }
        if op == "hitl.ask":
            wait = _input_route(route, await self._arequest(*route, timeout))
            try:
                while True:
                    reply = await self._arequest(*wait, timeout)
                    if (answer := _response_field(op, reply, "answer")) is not None:
                        return answer
            except (asyncio.CancelledError, errors.VisTimeout):
                cancel = wait._replace(method="DELETE", query={})
                try:
                    await self._arequest(*cancel, timeout)
                except errors.VisError:
                    pass
                raise
        if op in {"Shell.wait", "Shell.poll"}:
            if op == "Shell.wait":
                ended = await self._ashell_wait(route, timeout)
            else:
                ended = _shell_result(await self._arequest(*route, timeout))
            return ended and await self._aanswer(
                _whole_result(route.path_params, ended)
            )
        if op == "Attachment.list" and args["turns"] is not None:
            turns = _turn_selectors(args["turns"])
            history = (
                await self._arequest(
                    "GET",
                    "/v1/sessions/:sid/turns",
                    route.path_params,
                    {},
                    None,
                    timeout,
                )
                if any(type(turn) is int for turn in turns)
                else None
            )
            args = _artifact_args(args, turns, history)
        try:
            raw = await self._arequest(*route, timeout)
        except (errors.GatewayError, errors.PermissionDenied) as failure:
            raw = self._council_binding_error(op, failure)
        if op in {"Council.run", "Council.changed"}:
            return await self._acouncil_result(op, route, raw)
        result = _result(op, raw, args, route, getattr(self, "_token", None))
        if op in {"View.close", "View.archive"} and getattr(self, "_views", None):
            from blockether.vis._client import _aclose_view

            await _aclose_view(
                cast("GatewayBackend", self),
                route.path_params["view-id"],
            )
        return result

    def _poll_routes(
        self,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        timeout: float | None,
    ) -> Generator[RouteRequest | tuple[list[object], float], object, None]:
        from blockether.vis._backend._transport import _field

        request = RouteRequest(
            "GET",
            path.removesuffix("/events") if "/jobs/" in path else path,
            path_params,
            query,
            None,
        )
        deadline = None if timeout is None else time.monotonic() + timeout
        previous = None
        delay = 0.1
        while True:
            if deadline is not None and time.monotonic() >= deadline:
                raise errors.VisTimeout("event stream idle timeout")
            raw = yield request
            if "/jobs/" in request.path:
                events = [] if raw == previous else [raw]
                previous = raw
            else:
                events = _field(raw, "events", list)
                page = cast("JSONObject", raw)
                if "cursor" in page:
                    request = request._replace(
                        query={**request.query, "cursor": page["cursor"]}
                    )
                if page.get("dropped"):
                    raise errors.TransportError("signal subscription lost events")
            if events:
                delay = 0.1
                if timeout is not None:
                    deadline = time.monotonic() + timeout
            remaining = (
                delay if deadline is None else max(0, deadline - time.monotonic())
            )
            yield events, min(delay, remaining)
            if not events:
                delay = min(1.0, delay * 2)

    def _poll_stream(
        self,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        timeout: float | None,
    ) -> Iterator[object]:
        with closing(self._poll_routes(path, path_params, query, timeout)) as plan:
            request = next(plan)
            while True:
                raw = self._request(*cast(RouteRequest, request), None)
                events, delay = cast("tuple[list[object], float]", plan.send(raw))
                yield from events
                time.sleep(delay)
                request = next(plan)

    async def _apoll_stream(
        self,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        timeout: float | None,
    ) -> AsyncGenerator[object, None]:
        with closing(self._poll_routes(path, path_params, query, timeout)) as plan:
            request = next(plan)
            while True:
                raw = await self._arequest(*cast(RouteRequest, request), None)
                events, delay = cast("tuple[list[object], float]", plan.send(raw))
                for event in events:
                    yield event
                await asyncio.sleep(delay)
                request = next(plan)

    def _stream_settings(self, op: str, route: RouteRequest) -> RouteRequest:
        return route

    def _replay_source(self, route: RouteRequest, replay: _Replay) -> Iterator[object]:
        return self._stream(*route, replay.timeout())

    def _areplay_source(
        self, route: RouteRequest, replay: _Replay
    ) -> AsyncIterator[object]:
        return self._astream(*route, replay.timeout())

    def _replay_route(self, route: RouteRequest, replay: _Replay) -> RouteRequest:
        if "sids" in route.query:
            query = {**route.query, "sids": f"{route.query['sids']}:{replay.cursor}"}
        elif route.path == "/v1/sessions/:sid/events-since":
            query = {**route.query, "cursor": replay.cursor}
        else:
            query = route.query
        return route._replace(query=query)

    @staticmethod
    def _job_snapshot(
        route: RouteRequest, replay: _Replay, raw: object
    ) -> RouteRequest | None:
        if (
            replay.op == "Session.events"
            or not isinstance(raw, dict)
            or raw.get("is_elided") is not True
        ):
            return None
        if "id" in raw and _field(raw, "id", str) != route.path_params["job-id"]:
            raise errors.ProtocolError("unexpected job event")
        return route._replace(path=route.path.removesuffix("/events"))

    @staticmethod
    def _stream_item(
        route: RouteRequest, replay: _Replay, raw: object, sid: str | None
    ) -> Event | JobEvent | None:
        if replay.op == "Session.events":
            assert sid is not None
            return replay.event(raw, sid)
        return replay.job(raw, route.path_params["job-id"])

    def _replay_stream(
        self,
        route: RouteRequest,
        replay: _Replay,
    ) -> Generator[Event | JobEvent, None, None]:
        sid = route.path_params.get("sid")
        route = self._stream_settings(replay.op, route)
        polling = route.path == "/v1/sessions/:sid/events-since"
        while replay.running():
            request = self._replay_route(route, replay)
            try:
                if polling:
                    assert isinstance(sid, str)
                    page = self._request(*request, replay.timeout())
                    frames = replay.page(page, sid, replay.cursor)
                else:
                    frames = cast(
                        Generator[object, None, None],
                        self._replay_source(request, replay),
                    )
                with closing(frames):
                    for raw in frames:
                        if not replay.running():
                            return
                        if (
                            snapshot := self._job_snapshot(route, replay, raw)
                        ) is not None:
                            raw = self._request(*snapshot, replay.timeout())
                        item = self._stream_item(route, replay, raw, sid)
                        if item is not None:
                            replay.touch()
                            yield item
                            if isinstance(item, JobEvent) and item.is_done:
                                return
            except _REFUSALS:
                if not replay.running():
                    return
                raise
            except (errors.TransportError, OSError) as failure:
                if not replay.running():
                    return
                if getattr(self, "_closed", False) or getattr(
                    self, "_lease_error", None
                ):
                    raise
                if not self._reconnect_streams or (
                    polling and isinstance(failure, errors.VisTimeout)
                ):
                    raise
                if not replay.retry():
                    return
                replay.closed.wait(replay.pause(replay.delay))
                continue
            if not self._reconnect_streams:
                return
            if polling:
                replay.closed.wait(replay.poll_pause())
            elif replay.retry():
                replay.closed.wait(replay.pause(replay.delay))
            else:
                return

    async def _areplay_stream(
        self,
        route: RouteRequest,
        replay: _Replay,
    ) -> AsyncGenerator[Event | JobEvent, None]:
        sid = route.path_params.get("sid")
        route = self._stream_settings(replay.op, route)
        polling = route.path == "/v1/sessions/:sid/events-since"
        while replay.running():
            request = self._replay_route(route, replay)
            try:
                if polling:
                    assert isinstance(sid, str)
                    page = await self._arequest(*request, replay.timeout())
                    frames = _as_frames(replay.page(page, sid, replay.cursor))
                else:
                    frames = cast(
                        AsyncGenerator[object, None],
                        self._areplay_source(request, replay),
                    )
                async with aclosing(frames):
                    async for raw in frames:
                        if not replay.running():
                            return
                        if (
                            snapshot := self._job_snapshot(route, replay, raw)
                        ) is not None:
                            raw = await self._arequest(*snapshot, replay.timeout())
                        item = self._stream_item(route, replay, raw, sid)
                        if item is not None:
                            replay.touch()
                            yield item
                            if isinstance(item, JobEvent) and item.is_done:
                                return
            except _REFUSALS:
                if not replay.running():
                    return
                raise
            except (errors.TransportError, OSError) as failure:
                if not replay.running():
                    return
                if getattr(self, "_closed", False) or getattr(
                    self, "_lease_error", None
                ):
                    raise
                if not self._reconnect_streams or (
                    polling and isinstance(failure, errors.VisTimeout)
                ):
                    raise
                if not replay.retry():
                    return
                await asyncio.sleep(replay.pause(replay.delay))
                continue
            if not self._reconnect_streams:
                return
            if polling:
                await asyncio.sleep(replay.poll_pause())
            elif replay.retry():
                await asyncio.sleep(replay.pause(replay.delay))
            else:
                return

    def stream(
        self, op: str, args: Args, binding: Binding
    ) -> Generator[object, None, None]:
        route = self._dispatch.resolve(op, args, binding)
        if route is None:
            yield from cast("Iterable[object]", self._local(op, args, binding))
        elif (replay := args.get("_replay")) is not None:
            yield from self._replay_stream(route, replay)
        else:
            source = cast(Generator[object, None, None], self._stream(*route, None))
            with closing(source):
                for event in source:
                    yield _signal(event) if op == "events.subscribe" else event

    async def astream(
        self, op: str, args: Args, binding: Binding
    ) -> AsyncGenerator[object, None]:
        route = self._dispatch.resolve(op, args, binding)
        if route is None:
            local = await self._alocal(op, args, binding)
            for event in cast("Iterable[object]", local):
                yield event
            return
        replay = args.get("_replay")
        source = (
            self._areplay_stream(route, replay)
            if replay is not None
            else cast(AsyncGenerator[object, None], self._astream(*route, None))
        )
        async with aclosing(source):
            async for event in source:
                yield _signal(event) if op == "events.subscribe" else event

    def close(self) -> None:
        """Release transport resources. A transport with no resources does nothing."""

    async def aclose(self) -> None:
        """Release async transport resources."""

    def _request(
        self,
        method: str,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        body: object,
        timeout: float | None,
    ) -> object:
        operation = _OPERATIONS[(method, path)]
        is_binary = operation["request"] == "binary"
        reply = self.request(
            method,
            path,
            path=path_params,
            query=query,
            body=None if is_binary else body,
            content=cast(bytes, body) if is_binary else None,
            timeout=timeout,
        )
        if reply.status == 202 and _is_owner_turn_wait(method, path, query):
            self._pump(path_params["sid"], reply)
            return None
        return _decode_route(path, reply, operation)

    async def _arequest(
        self,
        method: str,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        body: object,
        timeout: float | None,
    ) -> object:
        operation = _OPERATIONS[(method, path)]
        is_binary = operation["request"] == "binary"
        reply = await self.arequest(
            method,
            path,
            path=path_params,
            query=query,
            body=None if is_binary else body,
            content=cast(bytes, body) if is_binary else None,
            timeout=timeout,
        )
        if reply.status == 202 and _is_owner_turn_wait(method, path, query):
            await self._apump(path_params["sid"], reply)
            return None
        return _decode_route(path, reply, operation)

    def _stream(
        self,
        method: str,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        body: object,
        timeout: float | None,
    ) -> Iterator[object]:
        raise NotImplementedError

    def _astream(
        self,
        method: str,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        body: object,
        timeout: float | None,
    ) -> AsyncIterator[object]:
        raise NotImplementedError

    def request(
        self,
        method: str,
        route: str,
        *,
        path: PathParams,
        query: QueryParams | None,
        body: object = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        raise NotImplementedError

    async def arequest(
        self,
        method: str,
        route: str,
        *,
        path: PathParams,
        query: QueryParams | None,
        body: object = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        raise NotImplementedError

    def session_options(self, project: str | PathLike[str]) -> SessionOptions:
        raise NotImplementedError

    def _local(self, op_id: str, args: Args, binding: Binding) -> object:
        if op_id == "tools.call":
            if binding.call is None and binding.session_id is not None:
                return _tool_result(self._request(*_session_tool(args, binding)))
            value = _callback_tool(args, binding)
            if inspect.isawaitable(value):
                value = asyncio.run(_await_tool(value))
            return _records.callback_result(value)
        if op_id == "Attachment.publish":
            route, metadata, attachments = _attachment_request(args, binding)
            return _published(route, self._request(*route, None), metadata, attachments)
        if op_id in _ROOT_OPS:
            sid = _binding.session_id(binding)
            row = self._request(
                "GET", "/v1/sessions/:sid", {"sid": sid}, {}, None, None
            )
            return _session_root(
                op_id, _response_field(op_id, row, "root", str), self.is_local
            )
        if op_id == "activity.publish":
            call = _binding.call(binding)
            return (
                self._request(
                    "POST",
                    _ACTIVITY_ROUTE,
                    {"sid": _binding.session_id(binding), "call_id": call["id"]},
                    {},
                    args["activity"].to_wire(),
                    None,
                )
                is not None
            )
        return self._pure(op_id, args, binding)

    async def _alocal(self, op_id: str, args: Args, binding: Binding) -> object:
        if op_id == "tools.call":
            if binding.call is None and binding.session_id is not None:
                return _tool_result(await self._arequest(*_session_tool(args, binding)))
            value = _callback_tool(args, binding)
            return _records.callback_result(
                await value if inspect.isawaitable(value) else value
            )
        if op_id == "Attachment.publish":
            route, metadata, attachments = await asyncio.to_thread(
                _attachment_request, args, binding
            )
            return _published(
                route, await self._arequest(*route, None), metadata, attachments
            )
        if op_id in _ROOT_OPS:
            sid = _binding.session_id(binding)
            row = await self._arequest(
                "GET", "/v1/sessions/:sid", {"sid": sid}, {}, None, None
            )
            return await asyncio.to_thread(
                _session_root,
                op_id,
                _response_field(op_id, row, "root", str),
                self.is_local,
            )
        if op_id == "activity.publish":
            call = _binding.call(binding)
            return (
                await self._arequest(
                    "POST",
                    _ACTIVITY_ROUTE,
                    {"sid": _binding.session_id(binding), "call_id": call["id"]},
                    {},
                    args["activity"].to_wire(),
                    None,
                )
                is not None
            )
        if op_id == "secrets.write_file":
            return await asyncio.to_thread(self._pure, op_id, args, binding)
        return self._pure(op_id, args, binding)

    @property
    def is_local(self) -> bool:
        return False

    def _pure(self, op_id: str, args: Args, binding: Binding) -> object:
        if RouteDispatch.operation(op_id)["scope"] == "call":
            call = _binding.call(binding)
            if op_id == "context.call_env":
                return call.get("env", {})
            if op_id == "context.is_detached":
                return bool(call.get("is_detached"))
            if op_id.startswith("slash."):
                from blockether.vis import slash

                status = "ok" if op_id == "slash.ok" else "error"
                return apply(partial(slash._result, status), args)
            if op_id.startswith("hooks."):
                from blockether.vis import hooks

                return apply(getattr(hooks, "_" + op_id.split(".", 1)[1]), args)
        if op_id == "Session.current":
            return {"id": _binding.session_id(binding)}
        if op_id == "Session.options":
            return self.session_options(args["project"])
        if op_id == "Space.council":
            return {"space_id": args["self"]["id"], "session_id": binding.session_id}
        if op_id == "context.env":
            return os.environ.get(cast(str, args["name"]), args.get("default"))
        if op_id == "context.provider":
            return (binding.call or {}).get("provider")
        if op_id == "secrets.write_file":
            from blockether.vis.secrets import _write_private_file

            return apply(_write_private_file, args)
        if op_id.startswith("python."):
            from blockether.vis import _outside

            return getattr(_outside, op_id.replace(".", "_"))()
        if op_id == "Attachment.show":
            row = args["self"]
            if not (row.get("media_type") or "").strip().lower().startswith("image/"):
                raise ValueError(
                    f"show_attachment: {row.get('filename')!r} is not an image."
                )
            return row
        if op_id == "tools.get":
            return args["name"]
        raise errors.NotSupported(f"{op_id} is not supported by this backend")
