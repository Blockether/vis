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
    Mapping,
)
from contextlib import aclosing, closing
from functools import wraps
from inspect import Parameter, Signature, isasyncgen, isgenerator, signature, unwrap
from types import MappingProxyType
from typing import (
    TYPE_CHECKING,
    Any,
    BinaryIO,
    Concatenate,
    Literal,
    ParamSpec,
    Protocol,
    TypeAlias,
    TypeVar,
    runtime_checkable,
)

from blockether.vis import _types_generated as _types
from blockether.vis._contracts import definition, schema
from blockether.vis._types_generated import JSONValue

from . import _transport as _client

if TYPE_CHECKING:
    from ._routes import RouteBackend

Query: TypeAlias = Mapping[str, str | int | float | bool | None] | None
_EMPTY_QUERY: Query = MappingProxyType({})
_MAX_DECISION_ARCHIVE = definition("gateway", "decision_archive_bytes")["maximum"]


_P = ParamSpec("_P")
_T = TypeVar("_T")
_Exchange = Generator[tuple[tuple[Any, ...], dict[str, Any]], _client.Response, _T]


class _RouteClient(Protocol):
    def _request(self, *args: Any, **kwargs: Any) -> _client.Response: ...


class _AsyncRouteClient(Protocol):
    async def _arequest(self, *args: Any, **kwargs: Any) -> _client.Response: ...


@runtime_checkable
class _StreamRouteClient(Protocol):
    @property
    def _backend(self) -> RouteBackend: ...


def _request(*args: Any, **kwargs: Any) -> tuple[tuple[Any, ...], dict[str, Any]]:
    return args, kwargs


def _publish_signature(wrapper: Any, source: Any) -> None:
    public = signature(source)
    if not hasattr(source, "__signature__"):
        result = public.return_annotation.removeprefix("_Exchange[").removesuffix("]")
        public = public.replace(return_annotation=result)
    wrapper.__signature__ = public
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
    async def request(self: AsyncRoutes, *args: Any, **kwargs: Any) -> _T:
        with closing(spec(self, *args, **kwargs)) as exchange:
            positional, options = next(exchange)
            response = await self._client._arequest(*positional, **options)
            return _complete(exchange, response)

    _publish_signature(request, spec)
    return request


def _async_method(
    route: Callable[Concatenate[Routes, _P], _T],
) -> Callable[Concatenate[AsyncRoutes, _P], Awaitable[_T]]:
    return _async_route(unwrap(route))


def _complete(exchange: _Exchange[_T], response: _client.Response) -> _T:
    try:
        exchange.send(response)
    except StopIteration as result:
        return result.value
    raise RuntimeError("a route must make one request")


class Routes:
    """One method for each gateway route that the SDK can call.

    Get it from `Client.routes`. Each method sends one request and returns
    the parsed answer. The method name is the HTTP method and the route. `body`
    and `query` use the wire schema of the gateway, not Python objects. For
    ordinary workflows, use `Client`, `Session` and `Turn` methods.

    A route failure raises `GatewayError`. An IO failure or a malformed answer
    raises `TransportError` or a subclass. A mutation is sent one time only.
    Use `post_decision_model` to stream a model over HTTP.

    ```python
    from blockether.vis import Client

    with Client.connect("http://127.0.0.1:7890") as client:
        usage = client.routes.get_session_usage("session-id")
        print(usage)
    ```
    """

    @_sync_route
    def get_session_tasks(
        self, session_id: str, *, timeout: float | None = None
    ) -> _Exchange[_types.TaskList]:
        """GET /v1/sessions/:sid/tasks — list the running and unread Tasks."""
        return (
            yield _request(
                "GET",
                "/v1/sessions/:sid/tasks",
                path={"sid": session_id},
                timeout=timeout,
            )
        ).json()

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

    @_sync_route
    def post_session_task_cancel(
        self, session_id: str, task_id: str, *, timeout: float | None = None
    ) -> _Exchange[_types.TaskCancel]:
        """POST /v1/sessions/:sid/tasks/:task-id/cancel — request a stop."""
        return (
            yield _request(
                "POST",
                "/v1/sessions/:sid/tasks/:task-id/cancel",
                path={"sid": session_id, "task-id": task_id},
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def post_session_task_acknowledge(
        self, session_id: str, task_id: str, *, timeout: float | None = None
    ) -> _Exchange[_types.TaskAcknowledgement]:
        """POST /v1/sessions/:sid/tasks/:task-id/acknowledge — mark a receipt as read."""
        return (
            yield _request(
                "POST",
                "/v1/sessions/:sid/tasks/:task-id/acknowledge",
                path={"sid": session_id, "task-id": task_id},
                timeout=timeout,
            )
        ).json()

    def __init__(self, client: _RouteClient) -> None:
        self._client = client

    @_sync_route
    def put_session_client_extensions(
        self, session_id: str, *, body: JSONValue, timeout: float | None = None
    ) -> _Exchange[_types.EmptyObject]:
        """PUT /v1/sessions/:sid/client-extensions — bind client-owned declarations."""
        return (
            yield _request(
                "PUT",
                "/v1/sessions/:sid/client-extensions",
                path={"sid": session_id},
                body=body,
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def delete_session_client_extensions(
        self, session_id: str, *, timeout: float | None = None
    ) -> _Exchange[_types.EmptyObject]:
        """DELETE /v1/sessions/:sid/client-extensions — detach owned callbacks."""
        return (
            yield _request(
                "DELETE",
                "/v1/sessions/:sid/client-extensions",
                path={"sid": session_id},
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def get_session_client_calls(
        self, session_id: str, *, timeout: float | None = None
    ) -> _Exchange[_types.ClientCalls]:
        """GET /v1/sessions/:sid/client-calls — retrieve pending owned calls."""
        return (
            yield _request(
                "GET",
                "/v1/sessions/:sid/client-calls",
                path={"sid": session_id},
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
    def get_capabilities(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.Capabilities]:
        """GET /v1/capabilities — json response."""
        response = yield _request(
            "GET", "/v1/capabilities", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_devices(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.Devices]:
        """GET /v1/devices — json response."""
        response = yield _request(
            "GET", "/v1/devices", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_devices(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.DeviceRegistered]:
        """POST /v1/devices — json response."""
        response = yield _request(
            "POST", "/v1/devices", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def delete_device(
        self, token: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.Removed]:
        """DELETE /v1/devices/:token — json response."""
        response = yield _request(
            "DELETE",
            "/v1/devices/:token",
            path={"token": token},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_devices_test(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.DeviceTest]:
        """POST /v1/devices/actions/test — json response."""
        response = yield _request(
            "POST", "/v1/devices/actions/test", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_fs(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.FsListing]:
        """GET /v1/fs — json response."""
        response = yield _request(
            "GET", "/v1/fs", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_fs_mkdir(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.FsEntry]:
        """POST /v1/fs/actions/mkdir — json response."""
        response = yield _request(
            "POST",
            "/v1/fs/actions/mkdir",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_mcp_servers(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.McpServers]:
        """GET /v1/mcp/servers — json response."""
        response = yield _request(
            "GET", "/v1/mcp/servers", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_mcp_servers(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpServer]:
        """POST /v1/mcp/servers — json response."""
        response = yield _request(
            "POST", "/v1/mcp/servers", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def delete_mcp_server(
        self, name: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.McpDeleted]:
        """DELETE /v1/mcp/servers/:name — json response."""
        response = yield _request(
            "DELETE",
            "/v1/mcp/servers/:name",
            path={"name": name},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def put_mcp_server(
        self,
        name: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpServer]:
        """PUT /v1/mcp/servers/:name — json response."""
        response = yield _request(
            "PUT",
            "/v1/mcp/servers/:name",
            path={"name": name},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_enable(
        self,
        name: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpServer]:
        """POST /v1/mcp/servers/:name/actions/enable — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/actions/enable",
            path={"name": name},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_kill(
        self, name: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.McpServer]:
        """POST /v1/mcp/servers/:name/actions/kill — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/actions/kill",
            path={"name": name},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_start(
        self, name: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.McpServer]:
        """POST /v1/mcp/servers/:name/actions/start — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/actions/start",
            path={"name": name},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_auth_cancel(
        self,
        name: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpAuthCancelled]:
        """POST /v1/mcp/servers/:name/auth/cancel — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/auth/cancel",
            path={"name": name},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_auth_complete(
        self,
        name: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpAuthFlow]:
        """POST /v1/mcp/servers/:name/auth/complete — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/auth/complete",
            path={"name": name},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_auth_logout(
        self,
        name: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpTokenStatus]:
        """POST /v1/mcp/servers/:name/auth/logout — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/auth/logout",
            path={"name": name},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_auth_poll(
        self,
        name: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpAuthFlow]:
        """POST /v1/mcp/servers/:name/auth/poll — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/auth/poll",
            path={"name": name},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_mcp_server_auth_start(
        self,
        name: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpAuthFlow]:
        """POST /v1/mcp/servers/:name/auth/start — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/:name/auth/start",
            path={"name": name},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_mcp_servers_test(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpTest]:
        """POST /v1/mcp/servers/actions/test — json response."""
        response = yield _request(
            "POST",
            "/v1/mcp/servers/actions/test",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_models(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.ModelsCatalog]:
        """GET /v1/models — json response."""
        response = yield _request(
            "GET", "/v1/models", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_projects(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.ProjectList]:
        """GET /v1/projects — json response."""
        response = yield _request(
            "GET", "/v1/projects", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_projects(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.Project]:
        """POST /v1/projects — json response."""
        response = yield _request(
            "POST", "/v1/projects", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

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
    def get_project(
        self,
        project_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.Project]:
        """GET /v1/projects/:pid — json response."""
        response = yield _request(
            "GET",
            "/v1/projects/:pid",
            path={"pid": project_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_project(
        self,
        project_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.Project]:
        """PATCH /v1/projects/:pid — json response."""
        response = yield _request(
            "PATCH",
            "/v1/projects/:pid",
            path={"pid": project_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def patch_project_sessions(
        self,
        project_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ProjectSessionsMoved]:
        """PATCH /v1/projects/:pid/sessions — json response."""
        response = yield _request(
            "PATCH",
            "/v1/projects/:pid/sessions",
            path={"pid": project_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_projects_ensure(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.Project]:
        """POST /v1/projects/actions/ensure — json response."""
        response = yield _request(
            "POST",
            "/v1/projects/actions/ensure",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_projects_overview(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.ProjectOverview]:
        """GET /v1/projects/overview — json response."""
        response = yield _request(
            "GET", "/v1/projects/overview", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_provider_presets(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.ProviderPresets]:
        """GET /v1/provider-presets — json response."""
        response = yield _request(
            "GET", "/v1/provider-presets", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_providers(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.RouterFleet]:
        """POST /v1/providers — json response."""
        response = yield _request(
            "POST", "/v1/providers", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def delete_provider(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.RouterFleet]:
        """DELETE /v1/providers/:provider-id — json response."""
        response = yield _request(
            "DELETE",
            "/v1/providers/:provider-id",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_provider_auth_cancel(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ProviderAuth]:
        """POST /v1/providers/:provider-id/auth/cancel — json response."""
        response = yield _request(
            "POST",
            "/v1/providers/:provider-id/auth/cancel",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_provider_auth_complete(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ProviderAuth]:
        """POST /v1/providers/:provider-id/auth/complete — json response."""
        response = yield _request(
            "POST",
            "/v1/providers/:provider-id/auth/complete",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_provider_auth_poll(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ProviderAuth]:
        """POST /v1/providers/:provider-id/auth/poll — json response."""
        response = yield _request(
            "POST",
            "/v1/providers/:provider-id/auth/poll",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_provider_auth_start(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ProviderAuth]:
        """POST /v1/providers/:provider-id/auth/start — json response."""
        response = yield _request(
            "POST",
            "/v1/providers/:provider-id/auth/start",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_provider_limits(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ProviderLimits]:
        """GET /v1/providers/:provider-id/limits — json response."""
        response = yield _request(
            "GET",
            "/v1/providers/:provider-id/limits",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_provider_reset_credits_consume(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ProviderResetOutcome]:
        """POST /v1/providers/:provider-id/reset-credits/consume — json response."""
        response = yield _request(
            "POST",
            "/v1/providers/:provider-id/reset-credits/consume",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_provider_logout(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ProviderAuth]:
        """POST /v1/providers/:provider-id/logout — json response."""
        response = yield _request(
            "POST",
            "/v1/providers/:provider-id/logout",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_provider_models(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ProviderModels]:
        """GET /v1/providers/:provider-id/models — json response."""
        response = yield _request(
            "GET",
            "/v1/providers/:provider-id/models",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_provider_status(
        self,
        provider_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ProviderStatus]:
        """GET /v1/providers/:provider-id/status — json response."""
        response = yield _request(
            "GET",
            "/v1/providers/:provider-id/status",
            path={"provider-id": provider_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_proxy(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.Proxy]:
        """GET /v1/proxy — json response."""
        response = yield _request(
            "GET", "/v1/proxy", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_router(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.RouterFleet]:
        """GET /v1/router — json response."""
        response = yield _request(
            "GET", "/v1/router", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def patch_router(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.RouterPatch]:
        """PATCH /v1/router — json response."""
        response = yield _request(
            "PATCH", "/v1/router", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def get_session_groups(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.SessionGroupPage]:
        """GET /v1/session-groups — the groups of one project, in the human's order."""
        response = yield _request(
            "GET", "/v1/session-groups", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_session_groups(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionGroupRecord]:
        """POST /v1/session-groups — create one group inside a project."""
        response = yield _request(
            "POST",
            "/v1/session-groups",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def delete_session_group(
        self,
        group_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionGroupDeleted]:
        """DELETE /v1/session-groups/:gid — drop a group and say what becomes of it."""
        response = yield _request(
            "DELETE",
            "/v1/session-groups/:gid",
            path={"gid": group_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_session_group(
        self,
        group_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionGroupRecord]:
        """PATCH /v1/session-groups/:gid — rename, recolour or reorder a group."""
        response = yield _request(
            "PATCH",
            "/v1/session-groups/:gid",
            path={"gid": group_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_runtimes(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.RuntimeList]:
        """GET /v1/runtimes — json response."""
        response = yield _request(
            "GET", "/v1/runtimes", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_sessions(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.SessionList]:
        """GET /v1/sessions — json response."""
        response = yield _request(
            "GET", "/v1/sessions", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_sessions(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionCreated]:
        """POST /v1/sessions — json response."""
        response = yield _request(
            "POST", "/v1/sessions", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def delete_session(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[None]:
        """DELETE /v1/sessions/:sid — empty response."""
        (
            yield _request(
                "DELETE",
                "/v1/sessions/:sid",
                path={"sid": session_id},
                query=query,
                timeout=timeout,
            )
        )
        return None

    @_sync_route
    def get_session(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionRecord]:
        """GET /v1/sessions/:sid — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_session(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionRecord]:
        """PATCH /v1/sessions/:sid — json response."""
        response = yield _request(
            "PATCH",
            "/v1/sessions/:sid",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_activity(
        self,
        session_id: str,
        activity_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ActivityPage]:
        """GET /v1/sessions/:sid/activity/:aid — a bounded page of complete Activity records.

        Query with after, limit and q. Follow history.next_after until it is
        null. When you combine pages into one copy, reject a changed revision.
        """
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/activity/:aid",
            path={"sid": session_id, "aid": activity_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_activity_export(
        self,
        session_id: str,
        activity_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/activity/:aid/export — complete unfiltered Activity text.

        The gateway streams this response, and the returned Response buffers its
        bytes. Supply revision to reject a changed history before the export
        starts. Raises ProtocolError if a concurrent change marks the export
        incomplete.
        """
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/activity/:aid/export",
            path={"sid": session_id, "aid": activity_id},
            query=query,
            timeout=timeout,
        )
        if response.content.endswith(
            b"\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n"
        ):
            from blockether.vis.errors import ProtocolError

            raise ProtocolError("Activity export is incomplete; reload and retry")
        return response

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
    def get_session_artifacts(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionArtifacts]:
        """GET /v1/sessions/:sid/artifacts — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/artifacts",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_attachments(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        content: bytes | None,
    ) -> _Exchange[_types.Upload]:
        """POST /v1/sessions/:sid/attachments — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/attachments",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            content=content,
        )
        return response.json()

    @_sync_route
    def post_session_run(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionBlock]:
        """POST /v1/sessions/:sid/run — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/run",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_session_cancel_current(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.TurnCancel]:
        """POST /v1/sessions/:sid/cancel-current — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/cancel-current",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_context(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionContext]:
        """GET /v1/sessions/:sid/context — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/context",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_prompt(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionPrompt]:
        """GET /v1/sessions/:sid/prompt — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/prompt",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_inspect(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionInspect]:
        """GET /v1/sessions/:sid/inspect — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/inspect",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_drain_queue(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TurnQueueStep]:
        """POST /v1/sessions/:sid/drain-queue — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/drain-queue",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_council_changed(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.CouncilWatchTask]:
        """POST /v1/sessions/:sid/council/changed — json response."""
        return (
            yield _request(
                "POST",
                "/v1/sessions/:sid/council/changed",
                path={"sid": session_id},
                query=query,
                timeout=timeout,
                body=body,
            )
        ).json()

    @_sync_route
    def get_session_events_since(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionEvents]:
        """GET /v1/sessions/:sid/events-since — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/events-since",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_forks(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionForkTurns]:
        """GET /v1/sessions/:sid/forks — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/forks",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_forks(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionWrapped]:
        """POST /v1/sessions/:sid/forks — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/forks",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_session_fs_actions_open(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionFsOpen]:
        """POST /v1/sessions/:sid/fs/actions/open — open one file in the editor."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/fs/actions/open",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_fs_file(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.FilePreview]:
        """GET /v1/sessions/:sid/fs/file — preview one workspace file by its kind."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/fs/file",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_fs_file_content(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/fs/file/content — binary response.

        Stream one recording or clip. Pass the path, expires and ticket of the
        content_url that the media preview of get_session_fs_file gives.
        """
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/fs/file/content",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def put_session_group(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionRecord]:
        """PUT /v1/sessions/:sid/group — file this session under a group."""
        response = yield _request(
            "PUT",
            "/v1/sessions/:sid/group",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_iteration_attachments(
        self,
        session_id: str,
        iteration_id: str,
        index: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/iterations/:iid/attachments/:idx — binary response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/iterations/:iid/attachments/:idx",
            path={"sid": session_id, "iid": iteration_id, "idx": index},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def get_session_iteration_attachment_link(
        self,
        session_id: str,
        iteration_id: str,
        index: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.AttachmentLink]:
        """GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/link — JSON response.

        Get a signed content_url for an attachment that keeps a reference to a
        file on the gateway machine. A frame, a download link or another app
        opens that address without the gateway token.
        """
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/iterations/:iid/attachments/:idx/link",
            path={"sid": session_id, "iid": iteration_id, "idx": index},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def put_session_iteration_attachment_agent_note(
        self,
        session_id: str,
        iteration_id: str,
        index: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.AgentNote]:
        """PUT /v1/sessions/:sid/iterations/:iid/attachments/:idx/agent-note — set the note of an HTML page for the model."""
        response = yield _request(
            "PUT",
            "/v1/sessions/:sid/iterations/:iid/attachments/:idx/agent-note",
            path={"sid": session_id, "iid": iteration_id, "idx": index},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_model(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionModelRecord]:
        """GET /v1/sessions/:sid/model — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/model",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_session_model(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionModelRecord]:
        """PATCH /v1/sessions/:sid/model — json response."""
        response = yield _request(
            "PATCH",
            "/v1/sessions/:sid/model",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_session_queue_send_now(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.QueueSendNow]:
        """POST /v1/sessions/:sid/queue/send-now — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/queue/send-now",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def put_session_read(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionRead]:
        """PUT /v1/sessions/:sid/read — how far this reader has read the session."""
        response = yield _request(
            "PUT",
            "/v1/sessions/:sid/read",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_session_release(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[None]:
        """POST /v1/sessions/:sid/release — empty response."""
        (
            yield _request(
                "POST",
                "/v1/sessions/:sid/release",
                path={"sid": session_id},
                query=query,
                timeout=timeout,
            )
        )
        return None

    @_sync_route
    def get_session_resources(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionResources]:
        """GET /v1/sessions/:sid/resources — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/resources",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_resources_logs(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionResourceLogs]:
        """GET /v1/sessions/:sid/resources/logs — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/resources/logs",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_resources_stop(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionResourceStop]:
        """POST /v1/sessions/:sid/resources/stop — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/resources/stop",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_resume_queue(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TurnQueueStep]:
        """POST /v1/sessions/:sid/resume-queue — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/resume-queue",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_seq(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionSeq]:
        """GET /v1/sessions/:sid/seq — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/seq",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_slashes(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionSlashes]:
        """GET /v1/sessions/:sid/slashes — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/slashes",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_keybindings(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.KeybindingList]:
        """GET /v1/sessions/:sid/keybindings — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/keybindings",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_keybindings_run(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.KeybindingRunResult]:
        """POST /v1/sessions/:sid/keybindings/run — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/keybindings/run",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_session_mcp_apps_rpc(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.McpAppRpcAnswer]:
        """POST /v1/sessions/:sid/mcp-apps/rpc — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/mcp-apps/rpc",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_snapshot(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/snapshot — binary response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/snapshot",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def get_session_trajectory(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionAtif]:
        """GET /v1/sessions/:sid/trajectory.json — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/trajectory.json",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_speech(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_client.Response | _types.VoiceJob]:
        """POST /v1/sessions/:sid/speech — audio for a short line or a synthesis job."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/speech",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json() if response.status == 202 else response

    @_sync_route
    def delete_session_speech_job(
        self,
        session_id: str,
        job_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.Forgotten]:
        """DELETE /v1/sessions/:sid/speech/jobs/:job-id — json response."""
        response = yield _request(
            "DELETE",
            "/v1/sessions/:sid/speech/jobs/:job-id",
            path={"sid": session_id, "job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_speech_job(
        self,
        session_id: str,
        job_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.VoiceJob]:
        """GET /v1/sessions/:sid/speech/jobs/:job-id — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/speech/jobs/:job-id",
            path={"sid": session_id, "job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_speech_job_audio(
        self,
        session_id: str,
        job_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/speech/jobs/:job-id/audio — binary response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/speech/jobs/:job-id/audio",
            path={"sid": session_id, "job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def get_session_suggest(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionSuggestions]:
        """GET /v1/sessions/:sid/suggest — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/suggest",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_transcript(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TranscriptRecord]:
        """GET /v1/sessions/:sid/transcript — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/transcript",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_transcript_html(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/transcript.html — html response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/transcript.html",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def get_session_transcript_md(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/transcript.md — markdown response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/transcript.md",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def get_session_turns(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TurnList]:
        """GET /v1/sessions/:sid/turns — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/turns",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_turns(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.TurnRecord]:
        """POST /v1/sessions/:sid/turns — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/turns",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def delete_session_turn(
        self,
        session_id: str,
        turn_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TurnCancel]:
        """DELETE /v1/sessions/:sid/turns/:tid — json response."""
        response = yield _request(
            "DELETE",
            "/v1/sessions/:sid/turns/:tid",
            path={"sid": session_id, "tid": turn_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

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
    def patch_session_turn(
        self,
        session_id: str,
        turn_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.TurnRecord]:
        """PATCH /v1/sessions/:sid/turns/:tid — json response."""
        response = yield _request(
            "PATCH",
            "/v1/sessions/:sid/turns/:tid",
            path={"sid": session_id, "tid": turn_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_turn_attachments(
        self,
        session_id: str,
        turn_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TurnAttachments]:
        """GET /v1/sessions/:sid/turns/:tid/attachments — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/turns/:tid/attachments",
            path={"sid": session_id, "tid": turn_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_turn_attachment(
        self,
        session_id: str,
        turn_id: str,
        attachment_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/sessions/:sid/turns/:tid/attachments/:aid — binary response.

        The bytes of one attachment that the user sent with the turn.
        """
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/turns/:tid/attachments/:aid",
            path={"sid": session_id, "tid": turn_id, "aid": attachment_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def post_session_turn_cancel(
        self,
        session_id: str,
        turn_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TurnCancel]:
        """POST /v1/sessions/:sid/turns/:tid/cancel — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/turns/:tid/cancel",
            path={"sid": session_id, "tid": turn_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_turn_trace(
        self,
        session_id: str,
        turn_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.TurnTrace]:
        """GET /v1/sessions/:sid/turns/:tid/trace — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/turns/:tid/trace",
            path={"sid": session_id, "tid": turn_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_usage(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionUsage]:
        """GET /v1/sessions/:sid/usage — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/usage",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_session_view(
        self,
        session_id: str,
        view_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ViewOutcome]:
        """POST /v1/sessions/:sid/views/:view-id/actions — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/views/:view-id/actions",
            path={"sid": session_id, "view-id": view_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_views_input(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.ViewRequests]:
        """GET /v1/sessions/:sid/views/input — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/views/input",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_views_live(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.AppList]:
        """GET /v1/sessions/:sid/views/live — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/views/live",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_views_live_view(
        self,
        session_id: str,
        view_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.AppView]:
        """GET /v1/sessions/:sid/views/live/:view-id — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/views/live/:view-id",
            path={"sid": session_id, "view-id": view_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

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
    def post_session_apps(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.AppDoorAnswer]:
        """POST /v1/sessions/:sid/apps — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/apps",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_apps(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.AppList]:
        """GET /v1/apps — json response."""
        response = yield _request(
            "GET", "/v1/apps", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_apps(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.AppDoorAnswer | _types.SdkViewResult]:
        """POST /v1/apps — answer an envelope or open a producer view."""
        response = yield _request(
            "POST", "/v1/apps", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def get_app(
        self, view_id: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.AppView]:
        """GET /v1/apps/:view-id — json response."""
        response = yield _request(
            "GET",
            "/v1/apps/:view-id",
            path={"view-id": view_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_app_actions(
        self,
        view_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ViewOutcome]:
        """POST /v1/apps/:view-id/actions — json response."""
        response = yield _request(
            "POST",
            "/v1/apps/:view-id/actions",
            path={"view-id": view_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_web_brand(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.WebBrand]:
        """GET /v1/web/brand — json response."""
        response = yield _request(
            "GET", "/v1/web/brand", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def put_web_brand(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.WebBrand]:
        """PUT /v1/web/brand — json response."""
        response = yield _request(
            "PUT", "/v1/web/brand", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def delete_web_brand(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[None]:
        """DELETE /v1/web/brand — empty response."""
        (
            yield _request(
                "DELETE", "/v1/web/brand", path={}, query=query, timeout=timeout
            )
        )
        return None

    @_sync_route
    def post_session_voice(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        content: bytes | None,
    ) -> _Exchange[_types.VoiceJob]:
        """POST /v1/sessions/:sid/voice — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/voice",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            content=content,
        )
        return response.json()

    @_sync_route
    def delete_session_voice_job(
        self,
        session_id: str,
        job_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.Forgotten]:
        """DELETE /v1/sessions/:sid/voice/jobs/:job-id — json response."""
        response = yield _request(
            "DELETE",
            "/v1/sessions/:sid/voice/jobs/:job-id",
            path={"sid": session_id, "job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_voice_job(
        self,
        session_id: str,
        job_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.VoiceJob]:
        """GET /v1/sessions/:sid/voice/jobs/:job-id — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/voice/jobs/:job-id",
            path={"sid": session_id, "job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_session_workspace(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionWorkspace]:
        """GET /v1/sessions/:sid/workspace — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/workspace",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_session_workspace_branch(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionWorkspaceBranches]:
        """PATCH /v1/sessions/:sid/workspace/branch — json response."""
        response = yield _request(
            "PATCH",
            "/v1/sessions/:sid/workspace/branch",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_workspace_branches(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.SessionWorkspaceBranches]:
        """GET /v1/sessions/:sid/workspace/branches — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/workspace/branches",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_session_workspace_root(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionWorkspace]:
        """PATCH /v1/sessions/:sid/workspace/root — json response."""
        response = yield _request(
            "PATCH",
            "/v1/sessions/:sid/workspace/root",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_sessions_archive(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SessionArchive]:
        """POST /v1/sessions/actions/archive — archive many sessions; skip working ones."""
        response = yield _request(
            "POST",
            "/v1/sessions/actions/archive",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_sessions_import(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        content: bytes | None,
    ) -> _Exchange[_types.SessionRecord]:
        """POST /v1/sessions/actions/import — restore a session snapshot."""
        response = yield _request(
            "POST",
            "/v1/sessions/actions/import",
            path={},
            query=query,
            timeout=timeout,
            content=content,
        )
        return response.json()

    @_sync_route
    def get_sessions_search(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.SessionSearch]:
        """GET /v1/sessions/actions/search — json response."""
        response = yield _request(
            "GET", "/v1/sessions/actions/search", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_machines_order(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.MachineOrder]:
        """POST /v1/machines/order — register gateway IDs and return their durable order."""
        response = yield _request(
            "POST",
            "/v1/machines/order",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_automations(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.AutomationsList]:
        """GET /v1/automations — json response."""
        response = yield _request(
            "GET", "/v1/automations", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_automations(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.AutomationsAutomation]:
        """POST /v1/automations — json response."""
        response = yield _request(
            "POST", "/v1/automations", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def get_automation_runs(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.AutomationsRunList]:
        """GET /v1/automations/runs — json response."""
        response = yield _request(
            "GET", "/v1/automations/runs", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_automation_run(
        self, run_id: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.AutomationsRun]:
        """GET /v1/automations/runs/:run-id — json response."""
        response = yield _request(
            "GET",
            "/v1/automations/runs/:run-id",
            path={"run-id": run_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_automation(
        self,
        automation_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.AutomationsAutomation]:
        """GET /v1/automations/:automation-id — json response."""
        response = yield _request(
            "GET",
            "/v1/automations/:automation-id",
            path={"automation-id": automation_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_automation(
        self,
        automation_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.AutomationsAutomation]:
        """PATCH /v1/automations/:automation-id — json response."""
        response = yield _request(
            "PATCH",
            "/v1/automations/:automation-id",
            path={"automation-id": automation_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def delete_automation(
        self,
        automation_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.AutomationsDeleted]:
        """DELETE /v1/automations/:automation-id — json response."""
        response = yield _request(
            "DELETE",
            "/v1/automations/:automation-id",
            path={"automation-id": automation_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_automation_run(
        self,
        automation_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.AutomationsRun]:
        """POST /v1/automations/:automation-id/run — json response."""
        response = yield _request(
            "POST",
            "/v1/automations/:automation-id/run",
            path={"automation-id": automation_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_automation_secrets(
        self,
        automation_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.AutomationsSecretCreated]:
        """POST /v1/automations/:automation-id/secrets — json response."""
        response = yield _request(
            "POST",
            "/v1/automations/:automation-id/secrets",
            path={"automation-id": automation_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_evals_agreement(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.EvalsAgreement]:
        """POST /v1/evals/agreement — json response."""
        response = yield _request(
            "POST",
            "/v1/evals/agreement",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_evals_compare(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.EvalsCaseComparison]:
        """POST /v1/evals/compare — json response."""
        response = yield _request(
            "POST",
            "/v1/evals/compare",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_evals_diagnose(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.EvalsDiagnosis]:
        """POST /v1/evals/diagnose — json response."""
        response = yield _request(
            "POST",
            "/v1/evals/diagnose",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_evals_labels(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.EvalsAgreement]:
        """POST /v1/evals/labels — json response."""
        response = yield _request(
            "POST", "/v1/evals/labels", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def post_evals_leaderboard(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.EvalsLeaderboard]:
        """POST /v1/evals/leaderboard — json response."""
        response = yield _request(
            "POST",
            "/v1/evals/leaderboard",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_evals_report(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.EvalsBenchReport]:
        """POST /v1/evals/report — json response."""
        response = yield _request(
            "POST", "/v1/evals/report", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def get_settings(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.Settings]:
        """GET /v1/settings — json response."""
        response = yield _request(
            "GET", "/v1/settings", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_settings(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.Setting]:
        """POST /v1/settings — json response."""
        response = yield _request(
            "POST", "/v1/settings", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def patch_settings(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.Settings]:
        """PATCH /v1/settings — json response."""
        response = yield _request(
            "PATCH", "/v1/settings", path={}, query=query, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def get_setting(
        self,
        setting_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.Setting]:
        """GET /v1/settings/:id — json response."""
        response = yield _request(
            "GET",
            "/v1/settings/:id",
            path={"id": setting_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def post_setting_preview(
        self,
        setting_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SettingPreviewResult]:
        """POST /v1/settings/:id/preview — json response."""
        response = yield _request(
            "POST",
            "/v1/settings/:id/preview",
            path={"id": setting_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_extensions_reload(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.ExtensionReload]:
        """POST /v1/extensions/reload — json response."""
        response = yield _request(
            "POST",
            "/v1/extensions/reload",
            path={},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def post_speech(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_client.Response | _types.VoiceJob]:
        """POST /v1/speech — audio for a short line or a synthesis job."""
        response = yield _request(
            "POST", "/v1/speech", path={}, query=query, timeout=timeout, body=body
        )
        return response.json() if response.status == 202 else response

    @_sync_route
    def delete_speech_job(
        self, job_id: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.Forgotten]:
        """DELETE /v1/speech/jobs/:job-id — json response."""
        response = yield _request(
            "DELETE",
            "/v1/speech/jobs/:job-id",
            path={"job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_speech_job(
        self, job_id: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.VoiceJob]:
        """GET /v1/speech/jobs/:job-id — json response."""
        response = yield _request(
            "GET",
            "/v1/speech/jobs/:job-id",
            path={"job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_speech_job_audio(
        self, job_id: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_client.Response]:
        """GET /v1/speech/jobs/:job-id/audio — binary response."""
        response = yield _request(
            "GET",
            "/v1/speech/jobs/:job-id/audio",
            path={"job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def get_speech_model(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.VoiceModel]:
        """GET /v1/speech/model — json response."""
        response = yield _request(
            "GET", "/v1/speech/model", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_speech_model(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.VoiceModel]:
        """POST /v1/speech/model — json response."""
        response = yield _request(
            "POST", "/v1/speech/model", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def get_speech_voices(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.SpeechVoices]:
        """GET /v1/speech/voices — json response."""
        response = yield _request(
            "GET", "/v1/speech/voices", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_speech_voices(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        content: bytes | None,
    ) -> _Exchange[_types.SpeechVoice]:
        """POST /v1/speech/voices — json response."""
        response = yield _request(
            "POST",
            "/v1/speech/voices",
            path={},
            query=query,
            timeout=timeout,
            content=content,
        )
        return response.json()

    @_sync_route
    def delete_speech_voice(
        self,
        voice_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.Forgotten]:
        """DELETE /v1/speech/voices/:voice-id — json response."""
        response = yield _request(
            "DELETE",
            "/v1/speech/voices/:voice-id",
            path={"voice-id": voice_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def patch_speech_voice(
        self,
        voice_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.SpeechVoice]:
        """PATCH /v1/speech/voices/:voice-id — json response."""
        response = yield _request(
            "PATCH",
            "/v1/speech/voices/:voice-id",
            path={"voice-id": voice_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_speech_voice_sample(
        self,
        voice_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_client.Response]:
        """GET /v1/speech/voices/:voice-id/sample — binary response."""
        response = yield _request(
            "GET",
            "/v1/speech/voices/:voice-id/sample",
            path={"voice-id": voice_id},
            query=query,
            timeout=timeout,
        )
        return response

    @_sync_route
    def get_decision_models(
        self, *, timeout: float | None = None
    ) -> _Exchange[_types.DecisionModels]:
        """GET /v1/decisions/models — installed and resident decision versions."""
        response = yield _request(
            "GET", "/v1/decisions/models", path={}, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_decision_model(
        self,
        *,
        content: BinaryIO,
        sha256: str,
        length: int,
        timeout: float | None = None,
    ) -> _Exchange[_types.DecisionModel]:
        """Stream a verified FP32 archive to POST /v1/decisions/models over HTTP."""
        if (
            not callable(getattr(content, "read", None))
            or not isinstance(sha256, str)
            or len(sha256) != 64
            or any(digit not in "0123456789abcdef" for digit in sha256)
            or type(length) is not int
            or not 1 <= length <= _MAX_DECISION_ARCHIVE
        ):
            raise ValueError("decision upload requires a bounded stream and SHA-256")
        response = yield _request(
            "POST",
            "/v1/decisions/models",
            content=content,
            upload_sha256=sha256,
            upload_length=length,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_decision_model(
        self, model_ref: str, *, timeout: float | None = None
    ) -> _Exchange[_types.DecisionModel]:
        """GET /v1/decisions/models/:model-ref — immutable status after upload."""
        return (
            yield _request(
                "GET",
                "/v1/decisions/models/:model-ref",
                path={"model-ref": model_ref},
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def get_decision_alias(
        self, alias: str, *, timeout: float | None = None
    ) -> _Exchange[_types.DecisionAlias]:
        """GET /v1/decisions/aliases/:alias — current ref before a CAS update."""
        return (
            yield _request(
                "GET",
                "/v1/decisions/aliases/:alias",
                path={"alias": alias},
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def put_decision_alias(
        self,
        alias: str,
        *,
        model_ref: str,
        expected_current: str | None = None,
        timeout: float | None = None,
    ) -> _Exchange[_types.DecisionAlias]:
        """PUT /v1/decisions/aliases/:alias — explicit compare-and-swap update."""
        return (
            yield _request(
                "PUT",
                "/v1/decisions/aliases/:alias",
                path={"alias": alias},
                body={"model_ref": model_ref, "expected_current": expected_current},
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def post_decision_training_job(
        self, *, body: JSONValue, timeout: float | None = None
    ) -> _Exchange[_types.DecisionJob]:
        """POST /v1/decisions/training/jobs — train on approved local data."""
        return (
            yield _request(
                "POST",
                "/v1/decisions/training/jobs",
                path={},
                body=body,
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def get_decision_training_job(
        self, job_id: str, *, timeout: float | None = None
    ) -> _Exchange[_types.DecisionJob]:
        """GET /v1/decisions/training/jobs/:job-id — durable progress."""
        return (
            yield _request(
                "GET",
                "/v1/decisions/training/jobs/:job-id",
                path={"job-id": job_id},
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def delete_decision_training_job(
        self, job_id: str, *, timeout: float | None = None
    ) -> _Exchange[_types.DecisionJob]:
        """DELETE /v1/decisions/training/jobs/:job-id — cancel or discard."""
        return (
            yield _request(
                "DELETE",
                "/v1/decisions/training/jobs/:job-id",
                path={"job-id": job_id},
                timeout=timeout,
            )
        ).json()

    @_sync_route
    def post_systemone(
        self, *, body: JSONValue, timeout: float | None = None
    ) -> _Exchange[_types.DecisionAnswer]:
        """POST /v1/systemone — typed decisions from an explicitly named model."""
        response = yield _request(
            "POST", "/v1/systemone", path={}, timeout=timeout, body=body
        )
        return response.json()

    @_sync_route
    def post_voice(
        self,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        content: bytes | None,
    ) -> _Exchange[_types.VoiceJob]:
        """POST /v1/voice — json response."""
        response = yield _request(
            "POST", "/v1/voice", path={}, query=query, timeout=timeout, content=content
        )
        return response.json()

    @_sync_route
    def delete_voice_job(
        self, job_id: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.Forgotten]:
        """DELETE /v1/voice/jobs/:job-id — json response."""
        response = yield _request(
            "DELETE",
            "/v1/voice/jobs/:job-id",
            path={"job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_voice_live_capabilities(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.VoiceLiveCapabilities]:
        """GET /v1/voice/live/capabilities — json response."""
        response = yield _request(
            "GET", "/v1/voice/live/capabilities", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_session_voice_live(
        self,
        session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
        body: JSONValue = None,
    ) -> _Exchange[_types.VoiceLiveStart]:
        """POST /v1/sessions/:sid/voice/live — json response."""
        response = yield _request(
            "POST",
            "/v1/sessions/:sid/voice/live",
            path={"sid": session_id},
            query=query,
            timeout=timeout,
            body=body,
        )
        return response.json()

    @_sync_route
    def get_session_voice_live(
        self,
        session_id: str,
        voice_session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.VoiceLiveSnapshot]:
        """GET /v1/sessions/:sid/voice/live/:vid — json response."""
        response = yield _request(
            "GET",
            "/v1/sessions/:sid/voice/live/:vid",
            path={"sid": session_id, "vid": voice_session_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def delete_session_voice_live(
        self,
        session_id: str,
        voice_session_id: str,
        *,
        query: Query = _EMPTY_QUERY,
        timeout: float | None = None,
    ) -> _Exchange[_types.VoiceLiveClosed]:
        """DELETE /v1/sessions/:sid/voice/live/:vid — json response."""
        response = yield _request(
            "DELETE",
            "/v1/sessions/:sid/voice/live/:vid",
            path={"sid": session_id, "vid": voice_session_id},
            query=query,
            timeout=timeout,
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

    @_sync_route
    def get_voice_job(
        self, job_id: str, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.VoiceJob]:
        """GET /v1/voice/jobs/:job-id — json response."""
        response = yield _request(
            "GET",
            "/v1/voice/jobs/:job-id",
            path={"job-id": job_id},
            query=query,
            timeout=timeout,
        )
        return response.json()

    @_sync_route
    def get_voice_model(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.VoiceModel]:
        """GET /v1/voice/model — json response."""
        response = yield _request(
            "GET", "/v1/voice/model", path={}, query=query, timeout=timeout
        )
        return response.json()

    @_sync_route
    def post_voice_model(
        self, *, query: Query = _EMPTY_QUERY, timeout: float | None = None
    ) -> _Exchange[_types.VoiceModel]:
        """POST /v1/voice/model — json response."""
        response = yield _request(
            "POST", "/v1/voice/model", path={}, query=query, timeout=timeout
        )
        return response.json()


class AsyncRoutes:
    """Async twin of the low-level gateway routes."""

    get_proxy = _async_method(Routes.get_proxy)
    get_session_client_calls = _async_method(Routes.get_session_client_calls)
    post_session_client_call_result = _async_method(
        Routes.post_session_client_call_result
    )

    def __init__(self, client: _AsyncRouteClient) -> None:
        self._client = client


def _add_owner_routes() -> None:
    have = {
        " ".join(method.__doc__.split()[:2])
        for method in vars(Routes).values()
        if callable(method) and method.__doc__
    }
    low_level = set(schema("sdk")["x-vis-sdk"]["low_level_routes"])
    for entry in schema("gateway")["x-vis-routes"]:
        for method, spec in entry["operations"].items():
            path: str = entry["path"]
            key = f"{method.upper()} {path}"
            if key in have or not (key in low_level or spec.get("sdk_owner")):
                continue
            aliases: dict[str, str] = {"sid": "session_id", "cid": "client_id"}
            names = {
                part[1:]: aliases.get(part[1:], part[1:].replace("-", "_"))
                for part in path.split("/")
                if part.startswith(":")
            }
            name = (
                method
                + "_"
                + "_".join(
                    part.replace("-", "_")
                    for part in path.split("/")[2:]
                    if not part.startswith(":") and part != "actions"
                )
            )
            if path.startswith("/v1/sessions/:sid/"):
                name = name.replace("_sessions_", "_session_", 1)
            if len(names) > 1 and path.endswith(":entry-id"):
                name = name.replace("_entries", "_entry")
            if hasattr(Routes, name):
                name += "_" + "_".join(names.values())
            source = _owner_route(name, method.upper(), path, names, spec)
            if spec["response"] == "sse":
                sync, async_ = _stream_routes(source, path, names)
                setattr(Routes, name, sync)
                setattr(AsyncRoutes, name, async_)
            else:
                setattr(Routes, name, _sync_route(source))


def _owner_route(
    name: str, method: str, path: str, names: dict[str, str], spec: dict[str, Any]
) -> Callable[..., Any]:
    parameter = Parameter
    request = spec["request"]
    body = {"json": "body", "binary": "content"}.get(request)
    response_type = _types.RESPONSE_TYPES.get(f"{method} {path}")
    annotation = (
        f"_types.{response_type}" if spec["response"] == "json" else "_client.Response"
    )
    if spec["response"] == "json" and any(
        "media" in item for item in spec.get("statuses", {}).values()
    ):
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
                        annotation=JSONValue if body == "body" else bytes,
                        default=None,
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

    def source(*args: Any, **kwargs: Any) -> _Exchange[Any]:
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
                return response.json() if response.content else None
        return response

    source.__name__ = name
    source.__doc__ = f"{method} {path} — call the SDK route."
    source.__signature__ = public
    return source


def _stream_routes(
    source: Callable[..., Any], path: str, names: dict[str, str]
) -> tuple[Callable[..., Any], Callable[..., Any]]:
    def params(self: Any, *args: Any, **kwargs: Any) -> tuple[Any, ...]:
        bound = signature(source).bind(self, *args, **kwargs)
        bound.apply_defaults()
        values = bound.arguments
        return (
            "GET",
            path,
            {wire: values[key] for wire, key in names.items()},
            values["query"],
            None,
            values["timeout"],
        )

    @wraps(source)
    def stream(self: Routes, *args: Any, **kwargs: Any) -> Iterator[Any]:
        client = self._client
        assert isinstance(client, _StreamRouteClient)
        events = client._backend._stream(*params(self, *args, **kwargs))
        assert isgenerator(events)
        with closing(events):
            yield from events

    @wraps(source)
    async def astream(
        self: AsyncRoutes, *args: Any, **kwargs: Any
    ) -> AsyncIterator[Any]:
        client = self._client
        assert isinstance(client, _StreamRouteClient)
        events = client._backend._astream(*params(self, *args, **kwargs))
        assert isasyncgen(events)
        async with aclosing(events):
            async for item in events:
                yield item

    _publish_signature(stream, source)
    _publish_signature(astream, source)
    return stream, astream


_add_owner_routes()

for _name, _sync in vars(Routes).items():
    if not _name.startswith("_") and not hasattr(AsyncRoutes, _name):
        setattr(AsyncRoutes, _name, _async_route(_sync.__wrapped__))
