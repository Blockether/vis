# SDK development

The package name is `vis-agent`. The import name is `blockether.vis`.

From `crates/gateway/vis-python-runtime`:

```sh
uv sync --inexact   # makes .venv with the SDK and the test tools
uv run pytest       # all tests, with 4 workers
```

`uv run pytest test/session_guide_test.py::NAME` starts no workers. `-n` sets another number.
Check types with `uv run pyright sdk/src resources package scripts` and style with `uv run ruff check`.
`uv run pyright -p sdk` uses the stricter settings of the published SDK. Its files in the `strict` list
of `sdk/pyproject.toml` pass all rules. When one more file passes, add it to the list.

The SDK is an editable install. It reads its sources and the contract from this checkout, so a
change needs no reinstall. The wheel has its own copy of the contract.

Maintain the view builders in `sdk/src/blockether/vis/_ui_generated.py`. Keep their test rows
and source plans in `sdk/src/blockether/vis/_builders.json`.
To regenerate the wire types in `_types_generated.py`, run `cargo run --bin vis-gen`.

A new gateway route needs no Python code: `_backend/_route_methods.py` makes a method for each route of the
contract. Write a method there only when it changes its arguments or its answer. A name that does not follow
from the route goes in the table `_NAMES`. Then run `uv run python -m blockether.vis.aio._generate`.

Name the type of each value. A shape of the contract has a type in `_types_generated.py`. Open data has a
named type in `_wire.py`, such as `JSONObject`. Ruff and the rule `sdk-loose-json` refuse `Any`, and the
rule also refuses `Mapping[str, object]`, `dict[str, object]` and `**name: object`.
Give keyword arguments `Unpack` of a `TypedDict`. For an operation that sends them in its request body,
`vis-gen` writes that class from the body in the contract, such as `SessionSendOptions`.
A builder of `ui` gives a `BuiltNode`. A parameter that takes nodes has the type `NodeInput`, so a type
checker finds a wrong key in a node that an author writes as a dict.
The same rules and the same Pyright test cover the workers in `package/` and `resources/vis-python/`.
The workers import types only under `TYPE_CHECKING`, so that they start as fast as without them.

`VIS_TEST_LOCAL_COMMAND` can select a built Vis engine for the live tests.

## Enrolled Native clients

A trusted Native host supplies an exclusive, pinned `_backend._native_auth.Session`.
Pass that session to `Client.native(session)` or `await AsyncClient.native(session)`.
The SDK does not discover or enroll a device, start a service, or ask for a token.
Use `client.routes` for routes or bind the client for SDK operations as usual.
`renew()` (await in async code) returns a **new** client. Rebind it and re-fetch
handles: previous bindings, entities and streams cannot use the new generation.
The host determines access and refresh expiry. Nothing is retried or renewed
automatically. `logout()`, `close()` and context exit revoke the current Native
session. Disposing an older client does not revoke its replacement.

### Identity HTTP routes

The gateway OpenAPI document describes two host routes. Both take `POST`, the exact
JSON body `{}`, and `Authorization: Vis-Identity <client>.<ticket>` with the current
credential. Neither route needs a Vis protocol header. Both return `Cache-Control:
no-store` and refuse invalid requests or credentials with an empty `403` response.

- `/v1/identity/session` returns `200` with `human` (32 byte values) and `role`
  (`Owner`, `Admin`, `Member`, or `Guest`). It does not renew the session.
- `/v1/identity/logout` returns `200` with `{"closed": true}`. It ends the current
  device session and its pending renewal without unenrolling the device or ending
  sessions on other devices. The closed credential cannot be reused.

These host routes are not SDK `client.routes` methods. Use `Client.native(...)`
(or `AsyncClient.native(...)`) to establish a checked session and `client.logout()`
(`await client.logout()` in async code) to revoke it through the trusted host.

### Private SDK-to-host transport

These messages are for the existing `Host.dispatch` port, not HTTP wire types.
The SDK requires a canonical HTTPS origin such as `https://office.example`
(no path or explicit default port), or numeric HTTP loopback (omit port 80).
The host must verify TLS and the gateway identity before sending credentials.
The host owns origin validation, signed exchanges, ticket storage, expiry,
revocation and authorization of **each** operation and stream read. It must not
return authentication material, redirect, retry, or use lease credentials. All
host calls must be bounded, including close and authentication; port calls are
serialized, and cancellation waits for an in-progress stream call to settle.

- `request`: JSON `method`, canonical relative `target` (including encoded query),
  `timeout_ms`, `media_type` (or null) and base64 `content`. The reply is JSON
  `status`, lowercase `headers` and base64 `content`. Only response metadata used
  by the SDK is surfaced. Error payloads and host exception text are discarded.
- `stream.open`: the same request plus integer `stream`. Open in SSE mode and
  return empty bytes on success. A stream id belongs only to its generation.
- `stream.next`: JSON `stream` and `timeout_ms`. Return at most one complete SSE
  record (data or heartbeat) per call, or empty bytes for EOF. Never read ahead
  across the port. Authorize the data immediately before returning it.
- `stream.close`: JSON `stream` and `timeout_ms`. Return empty bytes. Closing
  a missing handle must be safe, including after a lost open reply.

Report authentication failures as `Denied`, timeouts as `TimeoutError`, and
connection failures as `OSError`. The host must retire all of its old streams
and caches on rotation, expiry, revocation or logout, including when a stale
client can no longer dispatch a stream close. The SDK keeps no Native response
cache and does not reconnect a dropped stream. A Native client does not own a
local process, make a forward proxy, or register client-owned extensions.
