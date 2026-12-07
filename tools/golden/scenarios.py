"""Plans that share a scripted workspace and, when needed, a provider."""
from pathlib import Path
import json
from urllib.parse import urlencode

from provider import HOLD, QUEUED, TEXT, TOOL

ROOT = Path(__file__).resolve().parents[2]
HEADERS = {
    "accept": "application/json", "accept-encoding": "identity",
    "x-vis-protocol": "24", "x-vis-min-gateway-protocol": "24",
    "x-vis-client": "vis-tui", "x-vis-client-version": "0.9.2",
    "x-vis-client-pid": "${client_pid}",
}
AUTH = {"authorization": "Bearer ${token}", "x-vis-gateway-secret": "${token}"}
SID = "/v1/sessions/${session}"
MISSING = "00000000-0000-4000-8000-000000000033"
SDK_KIND = "python-sdk"


def step(method, path, *, query=None, data=None, capture=None, until=None,
         event_match=None, expect=None, headers=None, auth=True, contract=None):
    req = {"method": method, "path": path, "headers": dict(AUTH if auth else {})}
    result = {"request": req}
    req["headers"].update(headers or {})
    if query is not None:
        req["query"] = query
    if data is not None:
        req["headers"]["content-type"] = "application/json"
        req["body"] = data
    if capture:
        result["capture"] = {key: "/body/json" + value for key, value in capture.items()}
    if until:
        req["headers"]["accept"] = "text/event-stream"
        req["sse_until"] = until
    if event_match:
        req["sse_match"] = event_match
    if expect:
        result["expect"] = {"/status": expect}
    if contract:
        result["contract"] = contract
    return result


def get(path, **kw):
    return step("GET", path, **kw)


def post(path, data, **kw):
    return step("POST", path, data=data, **kw)


def expect_value(exchange, pointer, value):
    exchange.setdefault("expect", {})[pointer] = value
    return exchange


def plan(steps, *, provider=False, gated=False):
    return {"require_token": gated, "headers": HEADERS, "steps": steps, "provider": provider}


def create():
    return [post("/v1/sessions", {"channel": "tui", "title": "Golden session",
                                "root": "${workspace}", "runtime_id": "python",
                                "extensions": [], "idempotency_key": "tui:${idempotency}"},
                 query="include=resume", capture={"session": "/id"}, expect=201),
            get(SID, query="include=resume", expect=200),
            get(SID + "/workspace", expect=200),
            get(SID + "/seq", capture={"cursor": "/seq"}, expect=200)]


def submit(text, name, key):
    return post(SID + "/turns", {"request": text, "idempotency_key": key},
                capture={name: "/turn_id"}, expect=202)


def events(name, desired, alternatives=(), match=None):
    exchange = get("/v1/events", query="sids=${session}:${cursor}",
                   until=[desired, *alternatives], event_match={"turn_id": "${" + name + "}", **(match or {})},
                   expect=200)
    return expect_value(exchange, "/body/stop_event", desired)


def settled(name):
    return get(SID + "/turns/${" + name + "}")


def two_turns():
    stop = ("turn.failed", "turn.cancelled")
    return [*create(), submit(TEXT, "text", "golden-text"), events("text", "turn.completed", stop),
            settled("text"), get(SID + "/seq", capture={"cursor": "/seq"}, expect=200),
            submit(TOOL, "tool", "golden-tool"), events("tool", "turn.completed", stop), settled("tool")]


def fork_runtime_state():
    destination = "${fork}"
    return plan([*create(), submit(TOOL, "tool", "fork-state-tool"),
                 events("tool", "turn.completed", ("turn.failed", "turn.cancelled")),
                 post(SID + "/forks", {"through_turn_id": "${tool}"},
                      expect=200, capture={"fork": "/session/id"}),
                 get("/v1/sessions/" + destination + "/forks", expect=200)],
                provider=True) | {"runtime_packages": True, "separate_home": True}


def turns():
    return plan([*two_turns(), get(SID + "/transcript", query="limit=10&attachments=descriptors"),
                 get(SID + "/events-since", query="tasks=true&cursor=0", expect=200),
                 get(SID + "/seq", capture={"cursor": "/seq"}, expect=200),
                 submit(HOLD, "held", "golden-held"),
                 events("held", "turn.progress", match={"progress": "provider-call"}),
                 expect_value(submit(QUEUED, "queued", "golden-queued"), "/body/json/status", "queued"),
                 get(SID, query="include=queued"),
                 post(SID + "/turns/${held}/cancel", {}, expect=202),
                 events("held", "turn.cancelled", ("turn.failed", "turn.completed")),
                 settled("held"), settled("queued"), get(SID + "/transcript")], provider=True)


def attach():
    root = "/v1/attach"
    ctl = root + "/${attach_stream}"
    ready = get(root, until=["stream.ready"], expect=200)
    ready["request"]["sse_keep_open"] = True
    ready["capture"] = {"attach_stream": "/body/sse/0/data/json/stream_id"}
    return plan([
        create()[0], get(root, query="fleet=invalid", expect=400), ready,
        post(ctl, {"attach": [{"session_id": "${session}", "attach_id": 1}]}, expect=200),
        post(ctl, {"detach": ["${session}"]}, expect=200),
        post(ctl, {"attach": [{"session_id": "${session}", "attach_id": 2}]}, expect=200),
        post(ctl, {"oversize": " " * 65536}, expect=413),
    ], provider=True, gated=True) | {"runtime_packages": True, "separate_home": True}


def errors():
    return plan([get("/v1/sessions/" + MISSING, expect=404),
                 get("/v1/admin/status", expect=401, auth=False),
                 get("/v1/admin/status", expect=426, auth=False, headers={"x-vis-protocol": "1"}),
                 step("DELETE", "/v1/capabilities", expect=405)], gated=True)


def area(path):
    # The full OpenAPI document has its own files to keep the gateway sets small.
    if path == "/openapi.json":
        return "openapi"
    parts = path.split("/")[2:]
    if not path.startswith("/v1/") or parts[0] in {"admin", "capabilities", "proxy", "web", "devices"}:
        return "gateway"
    first = parts[0]
    if first in {"models", "provider-presets", "providers", "router", "mcp"}:
        return "providers"
    if first in {"apps", "state"} or first == "sessions" and len(parts) > 2 and parts[2] in {"views", "client-calls"}:
        return "sdk"
    if first in {"speech", "voice", "decisions"} or first == "sessions" and len(parts) > 2 and parts[2] in {"speech", "voice"}:
        return "media"
    if first in {"attach", "events"} or first == "sessions" and len(parts) > 2 and parts[2] in {"events-since", "seq"}:
        return "events"
    if first in {"automations", "fs"} or first == "sessions" and len(parts) > 2 and parts[2] in {"fs", "tasks", "bash", "resources", "agents", "council"}:
        return "host"
    if first == "sessions" and len(parts) > 2 and parts[2] in {"turns", "activity", "transcript", "transcript.html", "transcript.md", "usage", "iterations", "context", "prompt", "inspect", "trajectory.json"}:
        return "turns"
    return "sessions"


PARAMS = {
    "sid": "${session}", "pid": "${project}", "tid": "${turn}",
    "owner": "golden-sdk", "key": "absent", "provider-id": "golden-no-provider",
    "id": "subagent_models", "idx": "0", "path": "missing-golden-page",
}


def read_operation(route, mode):
    path = route["path"]
    concrete = "/".join(PARAMS.get(part[1:], MISSING) if part.startswith(":") else
                        PARAMS["path"] if part.startswith("*") else part for part in path.split("/"))
    query = None
    until = None
    headers = None
    if path == "/v1/attach":
        query, until = "fleet=true", ["stream.ready"]
    elif path == "/v1/events" and mode == "populated":
        query, until = "sids=${session}:0", ["turn.completed"]
    elif path == "/v1/fs":
        query = "path=${workspace}"
    elif path.endswith(("/fs/file", "/fs/file/content")):
        query = urlencode({"path": "golden.txt"})
    elif path == "/v1/sessions/actions/search":
        query = "q=Golden"
    if route.get("audience") == "sdk":
        headers = {"x-vis-client-id": "${sdk}"}
    if mode == "fresh":
        concrete = concrete.replace("${session}", MISSING).replace("${project}", MISSING).replace("${turn}", MISSING)
    exchange = get(concrete, query=query, headers=headers, until=until, contract=path)
    if path == "/v1/attach":
        exchange["capture"] = {"attach_stream": "/body/sse/0/data/json/stream_id"}
    return exchange


def routes():
    contract = json.loads((ROOT / "contract/schema/gateway.json").read_text())
    return [route for route in contract["x-vis-routes"] if "get" in route["operations"]]


def read_plans():
    result = {}
    for mode in ("fresh", "populated"):
        groups = {}
        for route in routes():
            groups.setdefault(area(route["path"]), []).append(read_operation(route, mode))
        for group, steps in groups.items():
            prelude = []
            if mode == "populated":
                prelude = [*two_turns(), get(SID + "/turns/${tool}", capture={"turn": "/turn_id"}),
                           post("/v1/projects/actions/ensure", {"root": "${workspace}", "name": "Golden project"},
                                capture={"project": "/id"})]
            if any("x-vis-client-id" in step["request"]["headers"] for step in steps):
                prelude.append(post("/v1/clients", {"kind": SDK_KIND, "name": "golden-sdk"}, capture={"sdk": "/client_id"}))
            if mode == "fresh" and group == "events":
                steps.append(get("/v1/events", query=f"sids={MISSING}:0",
                                 until=["session.deleted"], expect=200))
            result[f"read-{mode}-{group}"] = plan(prelude + steps, provider=(mode == "populated"))
    return result



MCP = "/v1/mcp/servers"
MCP_ROW = MCP + "/golden-fixture"


def mcp_management():
    # The fixture stays disabled. No external process, network or provider is needed.
    disabled = {"transport": "stdio", "command": "fixture", "args": ["test"], "enabled": False}
    return plan([
        get(MCP, expect=200),
        post(MCP, {"name": "Golden Fixture", "server": disabled}, expect=200),
        step("PUT", MCP_ROW, data={"server": {**disabled, "timeout_ms": 1234}}, expect=200),
        post(MCP_ROW + "/actions/enable", {"enabled": False}, expect=200),
        post(MCP_ROW + "/actions/kill", None, expect=200),
        post(MCP_ROW + "/actions/start", None, expect=200),
        post(MCP + "/actions/test", {"name": "???", "server": disabled}, expect=400),
        post(MCP_ROW + "/auth/start", {}, expect=404),
        post(MCP_ROW + "/auth/complete", {}, expect=400),
        post(MCP_ROW + "/auth/poll", {}, expect=400),
        post(MCP_ROW + "/auth/cancel", {"flow_id": "missing-flow"}, expect=200),
        post(MCP_ROW + "/auth/logout", {}, expect=200),
        step("DELETE", MCP_ROW, expect=200),
        post("/v1/sessions/" + MISSING + "/mcp-apps/rpc", {}, expect=400),
        get(MCP, expect=200),
    ])


def extension_callbacks():
    lease = {"x-vis-client-id": "${sdk}"}
    owner = {"x-vis-client-id": "${other_sdk}"}
    register = SID + "/client-extensions"
    calls = SID + "/client-calls"
    missing = calls + "/" + MISSING
    tool = {"name": "golden.echo", "tag": "observation", "hidden": False,
            "doc": "Return text.", "params": [], "varargs": True,
            "contract": {"version": 1, "name": "golden.echo", "tag": "observation",
                         "description": "Return text.", "signature": "(*args, **kwargs)",
                         "parameters": [], "returns": {"kind": "any", "name": "Any"}},
            "activity": {"presenter": "observation", "label": "Echo", "show_start": False}}
    ext = {"name": "golden-client", "alias": "golden", "description": "A fixture.", "symbols": [tool]}
    return plan([
        create()[0],
        post("/v1/clients", {"kind": SDK_KIND, "name": "golden-ext-a"}, capture={"sdk": "/client_id"}),
        post("/v1/clients", {"kind": SDK_KIND, "name": "golden-ext-b"}, capture={"other_sdk": "/client_id"}),
        get(calls, expect=403),
        step("PUT", register, data={"extensions": [{**ext, "symbols": [{**tool, "contract": {}}]}]},
             headers=lease, expect=400),
        step("PUT", register, data={"extensions": [ext]}, headers=lease, expect=200),
        get(calls, headers=lease, expect=200),
        get(calls, headers=owner, expect=403),
        post(missing + "/activity", {"headline": "Echo", "summary": "",
             "content": [{"type": "text", "text": "Echo"}]}, headers=lease, expect=410),
        post(missing + "/result", {"status": "success", "result": "fixture"}, headers=lease, expect=410),
        step("PUT", register, data={"extensions": [{**ext, "grants": []}]}, headers=lease, expect=400),
        step("DELETE", register, headers=owner, expect=403),
        step("DELETE", register, headers=lease, expect=200),
        get(SID + "/slashes", query="channel=invalid", expect=400),
        get(SID + "/keybindings", expect=200),
        post(SID + "/keybindings/run", {"extension": "golden-client", "key": "x"}, expect=404),
        post("/v1/extensions/reload", {"scope": "unknown"}, expect=400),
    ], provider=True)


def extension_center():
    reload = "/v1/extensions/reload"
    return plan([
        create()[0],
        post(reload, {"scope": "session"}, expect=400),
        post(reload, {"scope": "global", "target_id": "${session}"}, expect=400),
        post(reload, {"scope": "global"}, capture={"global_reload": "/reload_id"}, expect=200),
        post(reload, {"scope": "session", "target_id": "${session}"},
             capture={"session_reload": "/reload_id"}, expect=200),
        get(SID + "/events-since", query="cursor=0", expect=200),
        get(SID + "/keybindings", expect=200),
        post(SID + "/keybindings/run", {"extension": "no-package", "key": "x"}, expect=404),
    ], provider=True) | {"separate_home": True}


def attachment_refusals():
    sid = "/v1/sessions/" + MISSING
    artifact = sid + "/iterations/" + MISSING + "/attachments/0"
    recording = sid + "/turns/" + MISSING + "/attachments/" + MISSING
    invalid = {"query": "expires=9999999999999&ticket=invalid", "auth": False,
               "headers": {"x-vis-protocol": "1"}, "expect": 401}
    return plan([
        step("POST", sid + "/attachments", query="filename=clip.wav&media_type=audio%2Fwav", expect=404),
        step("PUT", artifact + "/agent-note", data={"text": "Page state"}, expect=404),
        get(artifact + "/link", expect=404), get(recording + "/link", expect=404),
        get(artifact, **invalid), get(recording, **invalid),
        get(sid + "/fs/file/content", **{**invalid, "query": "path=%2Fa&" + invalid["query"]}),
        step("POST", sid + "/fs/actions/open", data={"path": "x"}, expect=404),
        get(sid + "/suggest", expect=404),
        get(sid + "/workspace/branches", expect=409),
        step("PATCH", sid + "/workspace/branch", data={"branch": "trunk"}, expect=409),
        step("PATCH", sid + "/workspace/root", data={"path": "x"}, expect=200),
    ], gated=True)


def provider_auth_refusals():
    unknown = "/v1/providers/fixture-missing"
    flow = {"flow_id": "fixture-missing-flow"}
    return plan([
        post(unknown + "/auth/start", {}, expect=404),
        post(unknown + "/auth/complete", {**flow, "code": "fixture-code"}, expect=404),
        post(unknown + "/auth/poll", flow, expect=404),
        post(unknown + "/auth/cancel", flow, expect=200),
        post(unknown + "/logout", {}, expect=200),
    ], gated=True)


def file_routes():
    owner = {"x-vis-client-id": "${lease}"}
    sdk = SID + "/fs/actions/"
    picker = {"path": "${workspace}", "name": "Golden files"}
    payload = {"path": "Golden files/note.txt", "data": "A saved note.\n"}
    return plan([
        create()[0],
        post("/v1/clients", {"kind": SDK_KIND, "name": "golden-files"},
             capture={"lease": "/client_id"}),
        post("/v1/fs/actions/mkdir", picker, expect=201),
        post("/v1/fs/actions/mkdir", picker, expect=201),
        get("/v1/fs", query="path=${workspace}", expect=200),
        post(sdk + "write", payload, expect=403),
        post(sdk + "write", payload, headers=owner, expect=200),
        post(sdk + "write", {**payload, "data": "More.", "append": True}, headers=owner, expect=200),
        post(sdk + "read_text", {"path": payload["path"]}, headers=owner, expect=200),
        post(sdk + "mkdir", {"path": "Golden files/nested"}, headers=owner, expect=200),
        post(sdk + "copy", {"src": payload["path"], "dst": "copy.txt"}, headers=owner, expect=200),
        post(sdk + "move", {"src": "copy.txt", "dst": "moved.txt"}, headers=owner, expect=200),
        post(sdk + "remove", {"path": "moved.txt"}, headers=owner, expect=200),
    ], provider=True, gated=True) | {"separate_home": True}


def runtime_manuals():
    pages = ["runtime.babashka.sessions", "runtime.babashka.extension-packages",
             "runtime.babashka.hang-reports"]
    return plan([
        get("/docs", expect=200),
        *[get("/docs/" + page, expect=200) for page in pages],
        expect_value(get("/docs/" + pages[0] + ".md", expect=301),
                     "/headers/location/0", "/docs/" + pages[0]),
    ])


def plans():
    from coverage_plans import plans as coverage_plans

    return {
        **coverage_plans(),
        "runtime-manuals": runtime_manuals(),
        "runtime-manual-search": plan([get("/docs/assets/search.json", expect=200)]),
        "turns": turns(),
        "cover-attach": attach(),
        "session-fork-state": fork_runtime_state(),
        "errors": errors(),
        "provider-auth-refusals": provider_auth_refusals(),
        "mcp-management": mcp_management(),
        "extension-callbacks": extension_callbacks(),
        "extension-center": extension_center(),
        "loose-access-settings": plan([
            get("/v1/settings", expect=200) | {"settings_group": "extension:golden-loose-access"},
        ]) | {"separate_home": True, "runtime_packages": True},
        "attachment-refusals": attachment_refusals(),
        "file-routes": file_routes(),
        **read_plans(),
    }
