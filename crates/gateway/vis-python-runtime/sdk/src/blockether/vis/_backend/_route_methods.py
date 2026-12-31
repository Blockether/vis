"""The gateway routes of the SDK as methods, one for each route operation.

`Client.routes` gives the `Routes` object of a client. `Client` and
its session handles hold the workflow API and call these methods.
"""

from __future__ import annotations

from collections.abc import (
    AsyncIterator,
    Awaitable,
    Callable,
    Generator,
    Iterator,
)
from contextlib import aclosing, closing
from functools import wraps
from inspect import Parameter, Signature, isasyncgen, isgenerator, signature
from types import MappingProxyType
from typing import (
    TYPE_CHECKING,
    Concatenate,
    Literal,
    ParamSpec,
    Protocol,
    TypeAlias,
    TypeVar,
    Unpack,
    cast,
    runtime_checkable,
)

from blockether.vis import _types_generated as _types
from blockether.vis._contracts import schema
from blockether.vis._types_generated import JSONValue

from . import _transport as _client

if TYPE_CHECKING:
    from ._routes import RouteBackend

Query: TypeAlias = _client.QueryParams | None
_EMPTY_QUERY: Query = MappingProxyType({})
_StreamCall = tuple[
    str, str, _client.PathParams, _client.QueryParams, None, float | None
]


_P = ParamSpec("_P")
_T = TypeVar("_T")
_Call = tuple[tuple[str, str], _client.CallOptions]
_Exchange = Generator[_Call, _client.Response, _T]


class _RouteClient(Protocol):
    def _request(
        self, method: str, route: str, **options: Unpack[_client.CallOptions]
    ) -> _client.Response: ...


class _AsyncRouteClient(Protocol):
    async def _arequest(
        self, method: str, route: str, **options: Unpack[_client.CallOptions]
    ) -> _client.Response: ...


@runtime_checkable
class _StreamRouteClient(Protocol):
    @property
    def _backend(self) -> RouteBackend: ...


class _Signed(Protocol):
    __signature__: Signature


def _request(method: str, route: str, **options: Unpack[_client.CallOptions]) -> _Call:
    return (method, route), options


def _publish_signature(
    wrapper: Callable[..., object],
    source: Callable[..., object],
    result: str | None = None,
) -> None:
    public = signature(source)
    if result is not None:
        public = public.replace(return_annotation=result)
    elif not hasattr(source, "__signature__"):
        result = public.return_annotation.removeprefix("_Exchange[").removesuffix("]")
        public = public.replace(return_annotation=result)
    cast("_Signed", wrapper).__signature__ = public
    wrapper.__annotations__ = {
        **source.__annotations__,
        "return": public.return_annotation,
    }


def _sync_route(
    spec: Callable[Concatenate[Routes, _P], _Exchange[_T]],
) -> Callable[Concatenate[Routes, _P], _T]:
    @wraps(spec)
    def request(self: Routes, /, *args: _P.args, **kwargs: _P.kwargs) -> _T:
        with closing(spec(self, *args, **kwargs)) as exchange:
            positional, options = next(exchange)
            response = self._client._request(*positional, **options)
            return _complete(exchange, response)

    _publish_signature(request, spec)
    return request


def _async_route(spec: Callable[..., _Exchange[_T]]) -> Callable[..., Awaitable[_T]]:
    @wraps(spec)
    async def request(self: AsyncRoutes, *args: object, **kwargs: object) -> _T:
        with closing(spec(self, *args, **kwargs)) as exchange:
            positional, options = next(exchange)
            response = await self._client._arequest(*positional, **options)
            return _complete(exchange, response)

    _publish_signature(request, spec)
    return request


def _complete(exchange: _Exchange[_T], response: _client.Response) -> _T:
    try:
        exchange.send(response)
    except StopIteration as result:
        return result.value
    raise RuntimeError("a route must make one request")


class Routes:
    """One method for each gateway route that the SDK can call.

    Get it from `Client.routes`. A method normally sends one request and returns
    the parsed answer. The method name is the HTTP method and the route. `body`
    and `query` use the wire schema of the gateway, not Python objects. For
    ordinary workflows, use `Client`, `Session` and `Turn` methods.

    A route failure raises `GatewayError`. An IO failure or a malformed answer
    raises `TransportError` or a subclass. A mutation is sent one time only.

    ```python
    from blockether.vis import Client

    with Client.connect("http://127.0.0.1:7890") as client:
        usage = client.routes.get_session_usage("session-id")
        print(usage)
    ```
    """

    @_sync_route
    def get_session_task(
        self,
        session_id: str,
        task_id: str,
        *,
        include_record: bool = False,
        timeout: float | None = None,
    ) -> _Exchange[_types.TaskStatus]:
        """GET /v1/sessions/:sid/tasks/:task-id — read one Task.

        Set ``include_record`` to also read the record of a Task that runs an agent.
        """
        return (
            yield _request(
                "GET",
                "/v1/sessions/:sid/tasks/:task-id",
                path={"sid": session_id, "task-id": task_id},
                query={"include_record": "true"} if include_record else _EMPTY_QUERY,
                timeout=timeout,
            )
        ).json()

    def __init__(self, client: _RouteClient) -> None:
        self._client = client

    @_sync_route
    def put_session_client_plugins(
        self, session_id: str, *, body: JSONValue, timeout: float | None = None
    ) -> _Exchange[_types.EmptyObject]:
        """PUT /v1/sessions/:sid/client-plugins — bind client-owned declarations."""
        return (
            yield _request(
                "PUT",
                "/v1/sessions/:sid/client-plugins",
                path={"sid": session_id},
                body=body,
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def post_session_client_call_result(
        self,
        session_id: str,
        call_id: str,
        *,
        body: JSONValue,
        timeout: float | None = None,
    ) -> _Exchange[_types.EmptyObject]:
        """POST /v1/sessions/:sid/client-calls/:call_id/result — acknowledge one call."""
        return (
            yield _request(
                "POST",
                "/v1/sessions/:sid/client-calls/:call_id/result",
                path={"sid": session_id, "call_id": call_id},
                body=body,
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def post_session_client_call_activity(
        self,
        session_id: str,
        call_id: str,
        *,
        body: JSONValue,
        timeout: float | None = None,
    ) -> _Exchange[_types.EmptyObject]:
        """POST /v1/sessions/:sid/client-calls/:call_id/activity — publish presentation."""
        return (
            yield _request(
                "POST",
                "/v1/sessions/:sid/client-calls/:call_id/activity",
                path={"sid": session_id, "call_id": call_id},
                body=body,
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def delete_project(
        self,
        project_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ProjectDeleteResult | None]:
        """DELETE /v1/projects/:pid — return deleted IDs for a recursive delete."""
        if query is not None and isinstance(
            recursive := query.get("is_recursive"), bool
        ):
            query = {**query, "is_recursive": "true" if recursive else "false"}
        response = yield _request(
            "DELETE",
            "/v1/projects/:pid",
            path={"pid": project_id},
            query=query,
            timeout=timeout,
        )
        return None if response.status == 204 else response.json()

    @_sync_route
    def get_session_alert(
        self,
        session_id: str,
        *,
        reason: Literal["question", "answer"] | None = None,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionAlert]:
        """GET /v1/sessions/:sid/alert — read the alert, optionally by reason."""
        return (
            yield _request(
                "GET",
                "/v1/sessions/:sid/alert",
                path={"sid": session_id},
                query={"reason": reason} if reason is not None else _EMPTY_QUERY,
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def get_session_transcript_search(
        self,
        session_id: str,
        *,
        q: str | None = None,
        offset: int | None = None,
        limit: int | None = None,
        timeout: float | None = None,
    ) -> _Exchange[_types.TranscriptSearch]:
        """GET /v1/sessions/:sid/transcript/search — find text in one transcript."""
        query: dict[str, str | int] = {}
        if q is not None:
            query["q"] = q
        if offset is not None:
            query["offset"] = offset
        if limit is not None:
            query["limit"] = limit
        return (
            yield _request(
                "GET",
                "/v1/sessions/:sid/transcript/search",
                path={"sid": session_id},
                query=query,
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def get_session_turn(
        self,
        session_id: str,
        turn_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[
        _types.TurnRecord | _types.ClientCalls | _types.OwnerTurnWaitTimeout
    ]:
        """GET /v1/sessions/:sid/turns/:tid — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/turns/:tid",
            path={"sid": session_id, "tid": turn_id},
            query=query,
            timeout=timeout,
        )
        return response.json() if response.content else None

    @_sync_route
    def get_session_views_live_log(
        self,
        session_id: str,
        view_id: str,
        node_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ViewLog]:
        """GET /v1/sessions/:sid/views/live/:view-id/log — json response.

        The node rides the query string: node ids are free text a surface chose
        and may hold ``/``, which a path segment cannot carry.
        """
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/views/live/:view-id/log",
            path={"sid": session_id, "view-id": view_id},
            query={"node": node_id, **(query or {})},
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_live_views(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.AppDoorAnswer | _types.SdkViewResult]:
        """POST /v1/views/live — answer an envelope or open a producer view."""
        response = yield _request(
            "POST", "/v1/views/live", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def post_attach(
        self,
        stream_id: str,
        *,
        body: JSONValue,
        timeout: float | None = None,
    ) -> _Exchange[_types.AttachResponse]:
        """POST /v1/attach/:stream_id — change the sessions on a stream."""
        response = yield _request(
            "POST",
            "/v1/attach/:stream_id",
            path={"stream_id": stream_id},
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_systemone(
        self, *, body: _types.DecisionRequest, timeout: float | None = None
    ) -> _Exchange[_types.DecisionAnswer]:
        """POST /v1/systemone — local D1 decisions from text, images, or WAV.

        Send custom questions or a task preset. Routing and tool selection need
        criteria. Use up to four JPEG/PNG data URLs or one WAV data URL (Omni only).
        State may be null when media is supplied. The default model is d1-omni-600M.
        """
        response = yield _request(
            "POST", "/v1/systemone", path={}, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def get_session_voice_live_media(
        self,
        session_id: str,
        voice_session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/voice/live/:vid/media — WebSocket media is not supported by this SDK."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/voice/live/:vid/media",
            path={"sid": session_id, "vid": voice_session_id},
            query=query,
            timeout=timeout,
        )
        return response


class AsyncRoutes:
    """Async twin of the low-level gateway routes."""

    def __init__(self, client: _AsyncRouteClient) -> None:
        self._client = client


# The method names that do not follow from the route.
_NAMES = {
    "DELETE /v1/automations/:automation-id": "delete_automation",
    "PATCH /v1/automations/:automation-id": "patch_automation",
    "POST /v1/automations/:automation-id/run": "post_automation_run",
    "POST /v1/automations/:automation-id/secrets": "post_automation_secrets",
    "GET /v1/automations/runs": "get_automation_runs",
    "GET /v1/automations/runs/:run-id": "get_automation_run",
    "GET /v1/decisions/models": "get_decision_models",
    "GET /v1/decisions/models/:model-ref": "get_decision_model",
    "DELETE /v1/devices/:token": "delete_device",
    "DELETE /v1/mcp/servers/:name": "delete_mcp_server",
    "POST /v1/mcp/servers/:name/actions/enable": "post_mcp_server_enable",
    "POST /v1/mcp/servers/:name/actions/kill": "post_mcp_server_kill",
    "POST /v1/mcp/servers/:name/actions/start": "post_mcp_server_start",
    "POST /v1/mcp/servers/:name/auth/cancel": "post_mcp_server_auth_cancel",
    "POST /v1/mcp/servers/:name/auth/complete": "post_mcp_server_auth_complete",
    "POST /v1/mcp/servers/:name/auth/logout": "post_mcp_server_auth_logout",
    "POST /v1/mcp/servers/:name/auth/poll": "post_mcp_server_auth_poll",
    "POST /v1/mcp/servers/:name/auth/start": "post_mcp_server_auth_start",
    "PATCH /v1/projects/:pid": "patch_project",
    "PATCH /v1/projects/:pid/sessions": "patch_project_sessions",
    "DELETE /v1/providers/:provider-id": "delete_provider",
    "POST /v1/providers/:provider-id/accounts": "post_provider_accounts",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/cancel": "post_provider_account_auth_cancel",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/complete": "post_provider_account_auth_complete",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/poll": "post_provider_account_auth_poll",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/start": "post_provider_account_auth_start",
    "GET /v1/providers/:provider-id/accounts/:account-id/limits": "get_provider_account_limits",
    "POST /v1/providers/:provider-id/accounts/:account-id/logout": "post_provider_account_logout",
    "GET /v1/providers/:provider-id/accounts/:account-id/status": "get_provider_account_status",
    "POST /v1/providers/:provider-id/auth/cancel": "post_provider_auth_cancel",
    "POST /v1/providers/:provider-id/auth/complete": "post_provider_auth_complete",
    "POST /v1/providers/:provider-id/auth/poll": "post_provider_auth_poll",
    "POST /v1/providers/:provider-id/auth/start": "post_provider_auth_start",
    "GET /v1/providers/:provider-id/limits": "get_provider_limits",
    "POST /v1/providers/:provider-id/logout": "post_provider_logout",
    "POST /v1/providers/:provider-id/reset-credits/consume": "post_provider_reset_credits_consume",
    "GET /v1/providers/:provider-id/status": "get_provider_status",
    "DELETE /v1/sessions/:sid": "delete_session",
    "GET /v1/sessions/:sid": "get_session",
    "PATCH /v1/sessions/:sid": "patch_session",
    "POST /v1/sessions/:sid/fs/actions/open": "post_session_fs_actions_open",
    "GET /v1/sessions/:sid/iterations/:iid/attachments/:idx": "get_session_iteration_attachments",
    "PUT /v1/sessions/:sid/iterations/:iid/attachments/:idx/agent-note": "put_session_iteration_attachment_agent_note",
    "GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/link": "get_session_iteration_attachment_link",
    "DELETE /v1/sessions/:sid/spaces/:gid": "delete_session_space",
    "PUT /v1/sessions/:sid/spaces/:gid": "put_session_space",
    "POST /v1/sessions/:sid/tasks/:task-id/acknowledge": "post_session_task_acknowledge",
    "POST /v1/sessions/:sid/tasks/:task-id/cancel": "post_session_task_cancel",
    "GET /v1/sessions/:sid/trajectory.json": "get_session_trajectory",
    "GET /v1/sessions/:sid/transcript.html": "get_session_transcript_html",
    "GET /v1/sessions/:sid/transcript.md": "get_session_transcript_md",
    "DELETE /v1/sessions/:sid/turns/:tid": "delete_session_turn",
    "PATCH /v1/sessions/:sid/turns/:tid": "patch_session_turn",
    "GET /v1/sessions/:sid/turns/:tid/attachments": "get_session_turn_attachments",
    "GET /v1/sessions/:sid/turns/:tid/attachments/:aid": "get_session_turn_attachment",
    "POST /v1/sessions/:sid/turns/:tid/cancel": "post_session_turn_cancel",
    "GET /v1/sessions/:sid/turns/:tid/steps": "get_session_turn_steps",
    "POST /v1/sessions/:sid/views/:view-id/actions": "post_session_view",
    "POST /v1/sessions/:sid/views/launch": "post_session_view_launch",
    "GET /v1/sessions/:sid/views/live/:view-id": "get_session_views_live_view",
    "POST /v1/settings/:id/preview": "post_setting_preview",
    "DELETE /v1/spaces/:gid": "delete_space",
    "PATCH /v1/spaces/:gid": "patch_space",
    "DELETE /v1/speech/jobs/:job-id": "delete_speech_job",
    "GET /v1/speech/jobs/:job-id": "get_speech_job",
    "GET /v1/speech/jobs/:job-id/audio": "get_speech_job_audio",
    "DELETE /v1/speech/voices/:voice-id": "delete_speech_voice",
    "PATCH /v1/speech/voices/:voice-id": "patch_speech_voice",
    "GET /v1/speech/voices/:voice-id/sample": "get_speech_voice_sample",
    "GET /v1/views/live": "get_live_views",
    "GET /v1/views/live/:view-id": "get_live_view",
    "POST /v1/views/live/:view-id/actions": "post_live_view_actions",
    "DELETE /v1/voice/jobs/:job-id": "delete_voice_job",
    "GET /v1/voice/jobs/:job-id": "get_voice_job",
}
# The argument names of short path parameters.
_ARGUMENTS = {
    "aid": "attachment_id",
    "cid": "client_id",
    "gid": "space_id",
    "id": "setting_id",
    "idx": "index",
    "iid": "iteration_id",
    "pid": "project_id",
    "sid": "session_id",
    "tid": "turn_id",
    "vid": "voice_session_id",
}
# The routes whose arguments keep the short names, except the session.
_SHORT_ARGUMENTS = {
    "/v1/sessions/:sid/iterations/:iid/attachments/:idx/visualization",
    "/v1/sessions/:sid/prompt-audit/decisions/:id/resolve",
    "/v1/sessions/:sid/turns/:tid/attachments/:aid/link",
}


def _add_owner_routes() -> None:
    have = {
        " ".join(method.__doc__.split()[:2])
        for method in vars(Routes).values()
        if callable(method) and method.__doc__
    }
    taken = {*vars(Routes), *_NAMES.values()}
    for entry in schema("gateway")["x-vis-routes"]:
        path: str = entry["path"]
        arguments = {"sid": "session_id"} if path in _SHORT_ARGUMENTS else _ARGUMENTS
        names = {
            part[1:]: arguments.get(part[1:], part[1:].replace("-", "_"))
            for part in path.split("/")
            if part.startswith(":")
        }
        for method, spec in entry["operations"].items():
            key = f"{method.upper()} {path}"
            if (
                key in have
                or entry["audience"] != "sdk"
                or spec["response"] == "websocket"
            ):
                continue
            name = _NAMES.get(key) or _route_name(method, path, names, taken)
            taken.add(name)
            source = _owner_route(name, method.upper(), path, names, spec)
            if spec["response"] == "sse":
                sync, async_ = _stream_routes(source, path, names)
                setattr(Routes, name, sync)
                setattr(AsyncRoutes, name, async_)
            else:
                setattr(Routes, name, _sync_route(source))


def _route_name(method: str, path: str, names: dict[str, str], taken: set[str]) -> str:
    words = [
        part.replace("-", "_")
        for part in path.split("/")[2:]
        if not part.startswith(":") and part != "actions"
    ]
    name = "_".join([method, *words])
    if path.startswith("/v1/sessions/:sid/"):
        name = name.replace("_sessions_", "_session_", 1)
    if len(names) > 1 and path.endswith(":entry-id"):
        name = name.replace("_entries", "_entry")
    return "_".join([name, *names.values()]) if name in taken else name


def _owner_route(
    name: str,
    method: str,
    path: str,
    names: dict[str, str],
    spec: _client.RouteOperation,
) -> Callable[..., _Exchange[object]]:
    parameter = Parameter
    request = spec["request"]
    body = {"json": "body", "binary": "content"}.get(request)
    response_type = _types.RESPONSE_TYPES.get(f"{method} {path}")
    request_type = {"plugin_command": "_types.PluginCommand"}.get(
        spec.get("request_schema", "")
    )
    annotation = "None" if spec["response"] == "empty" else "_client.Response"
    if spec["response"] == "json":
        annotation = f"_types.{response_type}" if response_type else "None"
        if any("media" in item for item in spec.get("statuses", {}).values()):
            annotation = f"_client.Response | {annotation}"
    public = Signature(
        [
            parameter("self", parameter.POSITIONAL_OR_KEYWORD),
            *(
                parameter(item, parameter.POSITIONAL_OR_KEYWORD, annotation=str)
                for item in names.values()
            ),
            *(
                [
                    parameter(
                        body,
                        parameter.KEYWORD_ONLY,
                        annotation=request_type
                        or (JSONValue if body == "body" else bytes | None),
                        default=parameter.empty
                        if request_type or body == "content"
                        else None,
                    )
                ]
                if body
                else []
            ),
            parameter(
                "query", parameter.KEYWORD_ONLY, annotation=Query, default=_EMPTY_QUERY
            ),
            parameter(
                "timeout", parameter.KEYWORD_ONLY, annotation=float | None, default=None
            ),
        ],
        return_annotation=annotation,
    )

    def source(*args: object, **kwargs: object) -> _Exchange[object]:
        bound = public.bind(*args, **kwargs)
        bound.apply_defaults()
        values = bound.arguments
        payload = {body: values[body]} if body else {}
        response = yield _request(
            method,
            path,
            path={wire: values[key] for wire, key in names.items()},
            query=values["query"],
            timeout=values["timeout"],
            **payload,
        )
        if spec["response"] == "json":
            media = next(
                (
                    value
                    for key, value in response.headers.items()
                    if key.lower() == "content-type"
                ),
                "",
            )
            if (
                " | " not in annotation
                or media.split(";", 1)[0].strip() == "application/json"
            ):
                return response.json()
        return None if spec["response"] == "empty" else response

    source.__name__ = name
    source.__doc__ = f"{method} {path} — {spec['summary']}."
    source.__signature__ = public
    return source


def _stream_routes(
    source: Callable[..., _Exchange[object]], path: str, names: dict[str, str]
) -> tuple[Callable[..., object], Callable[..., object]]:
    def params(
        self: Routes | AsyncRoutes, *args: object, **kwargs: object
    ) -> _StreamCall:
        bound = signature(source).bind(self, *args, **kwargs)
        bound.apply_defaults()
        values = bound.arguments
        return (
            "GET",
            path,
            {wire: values[key] for wire, key in names.items()},
            values["query"] or {},
            None,
            values["timeout"],
        )

    @wraps(source)
    def stream(self: Routes, *args: object, **kwargs: object) -> Iterator[object]:
        client = self._client
        assert isinstance(client, _StreamRouteClient)
        events = client._backend._stream(*params(self, *args, **kwargs))
        assert isgenerator(events)
        with closing(events):
            yield from events

    @wraps(source)
    async def astream(
        self: AsyncRoutes, *args: object, **kwargs: object
    ) -> AsyncIterator[object]:
        client = self._client
        assert isinstance(client, _StreamRouteClient)
        events = client._backend._astream(*params(self, *args, **kwargs))
        assert isasyncgen(events)
        async with aclosing(events):
            async for item in events:
                yield item

    _publish_signature(stream, source, "Iterator[JSONValue]")
    _publish_signature(astream, source, "AsyncIterator[JSONValue]")
    return stream, astream


_add_owner_routes()

for _name, _sync in vars(Routes).items():
    if not _name.startswith("_") and not hasattr(AsyncRoutes, _name):
        setattr(AsyncRoutes, _name, _async_route(_sync.__wrapped__))
