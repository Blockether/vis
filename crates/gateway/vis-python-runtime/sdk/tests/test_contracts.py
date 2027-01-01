"""Canonical JSON Schemas validate payloads, not parallel vocabulary catalogs."""

from __future__ import annotations

import ast
import asyncio
import inspect
import json
import re
from pathlib import Path

import pytest
from blockether.vis import AsyncClient, Client, Session, _contracts, aio
from blockether.vis.errors import ProtocolError
from blockether.vis.types import DecisionRequest
from contract_requests import answer_errors
from jsonschema import Draft202012Validator
from sdk_paths import CONTRACT
from test_client import compatible, endpoint


def test_schemas_are_the_only_contract_resources():
    assert not list(_contracts._DATA.glob("*.json"))
    assert set(_contracts._SCHEMA_NAMES) == {
        path.stem for path in (_contracts._DATA / "schema").glob("*.json")
    }


@pytest.mark.parametrize("name", _contracts._SCHEMA_NAMES)
def test_each_schema_is_its_file_and_valid(name):
    source = _contracts.schema(name)
    assert source == json.loads(
        (_contracts._DATA / "schema" / f"{name}.json").read_text(encoding="utf-8")
    )
    Draft202012Validator.check_schema(source)


def test_gateway_schema_has_no_duplicate_object_keys():
    def unique_keys(pairs):
        result = {}
        for key, value in pairs:
            assert key not in result, f"Duplicate gateway schema key: {key}"
            result[key] = value
        return result

    json.loads(
        (_contracts._DATA / "schema/gateway.json").read_text(encoding="utf-8"),
        object_pairs_hook=unique_keys,
    )


def test_plugin_package_v2_uses_the_shared_schema():
    fixtures = CONTRACT / "fixtures"
    valid = json.loads((fixtures / "extension-v2.json").read_text(encoding="utf-8"))
    invalid = json.loads(
        (fixtures / "extension-v2-invalid.json").read_text(encoding="utf-8")
    )
    runtime = json.loads(
        (fixtures / "extension-declaration.json").read_text(encoding="utf-8")
    )
    assert _contracts.problems("extension", None, valid) == []
    assert _contracts.problems("extension", None, runtime) == []
    for label, descriptor in invalid.items():
        assert _contracts.problems("extension", None, descriptor), label


def test_plugin_package_definitions():
    path = CONTRACT / "fixtures/extension-definitions.json"
    value = json.loads(path.read_text(encoding="utf-8"))
    assert _contracts.problems("extension", None, value) == []
    value["tools"][0]["result"]["$ref"] = "#/$defs/Absent"
    assert any(
        "lookup" in msg and "#/$defs/Absent" in msg
        for msg in _contracts.problems("extension", None, value)
    )
    value["tools"][0]["result"]["$ref"] = "#/$defs/LookupResult"
    value["$defs"]["LookupResult"] = {"allOf": [{"$ref": "#/$defs/UserName"}]}
    value["$defs"]["UserName"] = {"$ref": "#/$defs/LookupResult"}
    assert any("cycle" in msg for msg in _contracts.problems("extension", None, value))


def test_python_extension_emits_a_json_declaration():
    from blockether import vis

    ext = vis.Plugin("greeter", description="Say hello.", prompt="Use greet.")

    @ext.tool
    def greet(name: str) -> str:
        """Greet a person."""
        return f"Hello, {name}!"

    @ext.slash("hello")
    def slash(args):
        return args

    value = ext.to_declaration()
    assert _contracts.problems("extension", None, value) == []
    assert json.loads(json.dumps(value)) == value
    assert ext.to_declaration() == value
    assert value["prompt"] == "Use greet."
    assert value["tools"][0]["id"] == "greet"
    assert value["tools"][0]["parameters"] == [
        {"name": "name", "type": "string", "required": True}
    ]
    assert "handler" not in value["tools"][0]
    assert isinstance(value["slash_commands"][0]["handler"], str)


def _open_fixture_app(payload):
    return payload


def test_python_contributions_use_the_shared_callback_rows():
    from blockether import vis

    ext = vis.Plugin("fixture", description="Describe the extension.")

    def callback(*args):
        """Run the fixture callback."""

    ext.hook(when="before", op="eval")(callback)
    ext.app(placement="session", key="home", title="Home", roles=["leader"])(
        _open_fixture_app
    )
    ext.keybinding("h", label="Hello")(callback)
    ext.keybinding("n", action="new-session")
    ext.automation("daily", triggers=[{"kind": "every", "seconds": 86400}])(callback)
    ext.provider("demo", "Demo")(callback)
    ext.network_filter(callback)
    ext.setting(
        "theme", label="Theme", type="string", default="dark", on_change=callback
    )

    value, callbacks = ext._declaration()
    assert _contracts.problems("extension", None, value) == []
    assert json.loads(json.dumps(value)) == value
    assert value["apps"][0]["handler"].endswith(":_open_fixture_app")
    ids = [
        value[field][0]["handler"]
        for field in ("hooks", "keybindings", "automations", "network_filters")
    ] + [
        value["providers"][0]["callbacks"]["get_token_fn"],
        value["settings"][0]["on_change"],
    ]
    assert len(set(ids)) == len(ids)
    assert all(callable(callbacks[handler]) for handler in ids)


def test_native_preload_accepts_names_but_not_qualified_vars():
    assert _contracts.problems("native-preload", None, ["example.my-module"]) == []
    assert _contracts.problems("native-preload", None, ["example.my-module/start!"])


def test_each_sample_answer_of_the_gateway_follows_the_contract():
    text = (CONTRACT / "fixtures/gateway-answers.json").read_text(encoding="utf-8")
    samples = json.loads(text)
    found = {
        call: errors
        for call, answer in samples["answers"].items()
        if (errors := answer_errors(call, answer))
    }
    for call, refusal in samples["errors"].items():
        if errors := answer_errors(call, refusal["body"], is_refusal=True):
            found[call] = errors
    assert found == {}


def test_gateway_routes_and_lease_policy_are_shared():
    gateway = _contracts.schema("gateway")
    routes = gateway["x-vis-routes"]
    operations = [
        operation for route in routes for operation in route["operations"].values()
    ]
    by_path = {route["path"]: route for route in routes}
    lease = gateway["x-vis-client-lease"]
    assert 0 < lease["touch_ms"] < lease["keepalive_ms"] < lease["ttl_ms"]
    assert 0 < lease["keepalive_timeout_ms"] < lease["keepalive_ms"]
    assert len(by_path) == len(routes)
    assert all(
        operation["tag"] in {"observation", "mutation"} for operation in operations
    )
    assert (
        by_path["/v1/sessions/:sid/council/changed"]["operations"]["post"]["tag"]
        == "observation"
    )
    assert {operation["request"] for operation in operations} <= {
        "none",
        "json",
        "binary",
    }


def test_public_contracts_export_media_type():
    from blockether.vis import contracts

    assert contracts.media_type(b"OggS", "audio") == "audio/ogg"
    assert contracts.media_type(b"not media", "audio") is None


def test_extension_readiness_progress_matches_the_gateway_contract():
    payload = {
        "turn_id": "turn-1",
        "progress": "extension-readiness",
        "extension_wait": {
            "stage": "preparing",
            "started_at": 1000,
            "package": "vis-spel",
        },
    }
    assert _contracts.validate("gateway", "turn_progress_payload", payload) is payload
    with pytest.raises(ValueError):
        _contracts.validate(
            "gateway",
            "turn_progress_payload",
            {
                **payload,
                "extension_wait": {**payload["extension_wait"], "path": "/tmp"},
            },
        )


@pytest.mark.parametrize(
    "name",
    [
        "ops",
        "../view",
        "https://example.com/schema",
    ],
)
def test_schema_refuses_unknown_names(name):
    with pytest.raises(ValueError):
        _contracts.schema(name)


def test_payload_free_validation():
    declaration = {"presenter": "tests", "label": "Checking"}
    assert _contracts.validate("activity", "declaration", declaration) is declaration
    for bad in (
        {"presenter": "unknown"},
        {"presenter": "tests", "label": "one\ntwo"},
        {"presenter": "tests", "secret": "do-not-echo"},
    ):
        with pytest.raises(ValueError) as error:
            _contracts.validate("activity", "declaration", bad)
        assert "do-not-echo" not in str(error.value)
    with pytest.raises(
        ValueError, match=r": label does not match the pattern .* \(pattern\)"
    ):
        _contracts.validate(
            "activity", "declaration", {"presenter": "tests", "label": "one\ntwo"}
        )
    with pytest.raises(ValueError):
        _contracts.validate("view", "missing-definition", {})


def test_extension_declarations_use_the_canonical_config_contract():
    declaration = {
        "plugins": {
            "vis-tools": {
                "source": "https://github.com/example/vis-tools",
                "subdirectory": "extensions/vis-tools",
                "revision": "a" * 40,
            }
        }
    }
    assert _contracts.validate("config", "config", declaration) is declaration
    for spec in (
        {},
        {"source": "./tools", "trust": True},
        {"source": "./tools", "revision": "main"},
        {"source": "./tools", "version": "1.0.0", "revision": "a" * 40},
    ):
        with pytest.raises(ValueError):
            _contracts.validate("config", "config", {"plugins": {"vis-tools": spec}})


@pytest.mark.parametrize(
    "block",
    [
        {
            "id": "c",
            "type": "conversation",
            "text": "The work is ready.",
            "phase": "answer",
        },
        {
            "id": "p",
            "type": "conversation",
            "text": "I will check.",
            "phase": "progress",
        },
        {"id": "v", "type": "visual", "markdown": "```mermaid\ngraph TD; A-->B\n```"},
        {"id": "s", "type": "silence", "reason": "user_requested"},
    ],
)
def test_handsfree_content_resolves_the_registered_voice_schema(block):
    assert _contracts.validate("content", "block", block) == block


@pytest.mark.parametrize("text", ["", "x" * 401, "**Markup**", "https://example.com"])
def test_handsfree_conversation_rejects_invalid_speech(text):
    with pytest.raises(ValueError, match="invalid content.block contract"):
        _contracts.validate(
            "content",
            "block",
            {"id": "c", "type": "conversation", "text": text, "phase": "answer"},
        )


def _camel(name):
    return "".join(
        part[:1].upper() + part[1:] for part in re.split(r"[^0-9A-Za-z]+", name) if part
    )


_TYPES = Path(__file__).parents[1] / "src/blockether/vis/_types_generated.py"


def _generated_response_types():
    module = ast.parse(_TYPES.read_text(encoding="utf-8"))
    return next(
        ast.literal_eval(node.value)
        for node in module.body
        if isinstance(node, ast.AnnAssign) and node.target.id == "RESPONSE_TYPES"
    )


def test_each_json_route_has_a_response_type():
    module = ast.parse(_TYPES.read_text(encoding="utf-8"))
    names = {node.name for node in module.body if isinstance(node, ast.ClassDef)}
    names.update(
        node.target.id for node in module.body if isinstance(node, ast.AnnAssign)
    )
    names.update(
        target.id
        for node in module.body
        if isinstance(node, ast.Assign)
        and isinstance(node.value, ast.Call)
        and isinstance(node.value.func, ast.Name)
        and node.value.func.id == "TypedDict"
        for target in node.targets
        if isinstance(target, ast.Name)
    )
    responses = _generated_response_types()
    for route in _contracts.schema("gateway")["x-vis-routes"]:
        for method, operation in route["operations"].items():
            if operation["response"] == "json":
                assert responses[f"{method.upper()} {route['path']}"] in names


def _public_route_methods():
    client = Client.gateway("http://127.0.0.1:1")
    methods = {}
    for name in dir(client.routes):
        if name.startswith("_"):
            continue
        method = getattr(client.routes, name)
        match = re.match(
            r"(GET|POST|PUT|PATCH|DELETE) (/\S+)", inspect.getdoc(method) or ""
        )
        if match:
            methods[" ".join(match.groups())] = method
    return methods


@pytest.mark.parametrize(
    "operation, shape, valid, invalid",
    [
        (
            "session",
            "identity_session",
            {"human": [255] * 32, "role": "Member"},
            [
                {"human": [0] * 31, "role": "Owner"},
                {"human": [256] * 32, "role": "Admin"},
                {"human": [0] * 32, "role": "guest"},
            ],
        ),
        ("logout", "identity_logout", {"closed": True}, [{"closed": False}, {}]),
    ],
)
def test_identity_portal_routes_are_typed_but_not_sdk_methods(
    operation, shape, valid, invalid
):
    path = f"/v1/identity/{operation}"
    route = next(
        route
        for route in _contracts.schema("gateway")["x-vis-routes"]
        if route["path"] == path
    )
    assert route["audience"] == "host"
    post = route["operations"]["post"]
    assert post["security"] == "identity"
    assert post["protocol_exempt"] is True
    assert post["request_schema"] == "empty_object"
    assert post["statuses"]["403"]["transport"] == "empty"
    assert post["response_schema"] == shape
    assert _generated_response_types()[f"POST {path}"] == _camel(shape)
    assert f"POST {path}" not in _public_route_methods()
    assert _contracts.problems("gateway", shape, valid) == []
    for value in invalid:
        assert _contracts.problems("gateway", shape, value)


def test_sdk_route_answers_follow_the_wire_contract():
    operations = {
        f"{method.upper()} {route['path']}": operation
        for route in _contracts.schema("gateway")["x-vis-routes"]
        for method, operation in route["operations"].items()
    }
    responses = _generated_response_types()
    for key, method in _public_route_methods().items():
        declaration = operations[key]
        if declaration["response"] != "json":
            continue
        annotation = inspect.signature(method).return_annotation
        expected = "_types." + responses[key]
        variants = declaration.get("statuses", {})
        if any("media" in variant for variant in variants.values()):
            expected = "_client.Response | " + expected
        primary = declaration["response_schema"]
        definition = _contracts.schema("gateway")["$defs"].get(primary, {})
        covered = {primary} | {
            branch["$ref"].removeprefix("#/$defs/")
            for branch in definition.get("oneOf", [])
            if branch.get("$ref", "").startswith("#/$defs/")
        }
        schemas = dict.fromkeys(
            variant["schema"]
            for status, variant in sorted(variants.items())
            if status.startswith("2")
            and "schema" in variant
            and variant["schema"] not in covered
        )
        expected += "".join(" | _types." + _camel(shape) for shape in schemas)
        assert annotation == expected, key


def test_each_named_route_is_in_the_contract():
    from blockether.vis._backend import _route_methods as routes

    methods = _public_route_methods()
    assert {key: methods[key].__name__ for key in routes._NAMES} == routes._NAMES
    paths = {route["path"] for route in _contracts.schema("gateway")["x-vis-routes"]}
    assert routes._SHORT_ARGUMENTS <= paths


def test_an_empty_answer_is_an_error_only_where_the_contract_promises_json():
    def respond(method, path, body):
        return compatible(method, path, body) or (200, b"", "application/json")

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert client.routes.delete_session("sid") is None
        for read in (client.routes.get_devices, client.routes.get_automations):
            with pytest.raises(ProtocolError):
                read()


@pytest.mark.parametrize(
    "route,args", [("post_speech", ()), ("post_session_speech", ("sid",))]
)
def test_speech_route_decodes_only_a_job_as_json(route, args):
    from blockether.vis.types import Response

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if json.loads(body)["text"] == "Short":
            return 200, b"RIFF", "audio/wav"
        return 202, {"status": "running"}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        speak = getattr(client.routes, route)
        audio = speak(*args, body={"text": "Short"})
        assert isinstance(audio, Response) and audio.content == b"RIFF"
        assert speak(*args, body={"text": "Long"}) == {"status": "running"}


@pytest.mark.parametrize(
    "body",
    [
        pytest.param(
            {
                "model": "d1-3B",
                "state": None,
                "images": ["data:image/png;base64,AA=="],
                "questions": {
                    "animal": {
                        "type": "choice",
                        "instructions": "Identify the animal.",
                        "criteria": ["cat", "dog"],
                    }
                },
            },
            id="image-and-question",
        ),
        pytest.param(
            {
                "model": "d1-omni-600M",
                "state": None,
                "files": ["data:audio/wav;base64,AA=="],
                "task": "routing",
                "criteria": ["speech", "music"],
            },
            id="audio-and-task",
        ),
    ],
)
def test_systemone_sends_multimedia_decision_requests(body: DecisionRequest):
    model = body.get("model")
    assert model is not None
    answer = {
        "model": model,
        "routing": {"model": model, "model_ref": model, "precision": "int8"},
        "answers": {},
        "usage": {"input_tokens": 3, "output_tokens": 0},
    }
    _contracts.validate("gateway", "decision_answer", answer)

    def respond(method, path, raw):
        if result := compatible(method, path, raw):
            return result
        assert (method, path) == ("POST", "/v1/systemone")
        payload = json.loads(raw)
        assert payload == body
        _contracts.validate("gateway", "decision_request", payload)
        return 200, answer

    async def infer_async(url):
        async with AsyncClient.gateway(url) as client:
            assert await client.routes.post_systemone(body=body) == answer

    with endpoint(respond) as (url, _):
        with Client.gateway(url) as client:
            assert client.routes.post_systemone(body=body) == answer
        asyncio.run(infer_async(url))


def test_delete_project_decodes_only_the_recursive_answer():
    result = {"project_id": "p", "deleted_session_ids": ["s"], "session_count": 1}

    def respond(method, path, body):
        if answer := compatible(method, path, body):
            return answer
        assert method == "DELETE"
        if path == "/v1/projects/p?is_recursive=true":
            return 200, result
        assert path == "/v1/projects/p"
        return 204, b"", "application/json"

    async def delete_async(url):
        async with AsyncClient.gateway(url) as client:
            assert await client.routes.delete_project("p") is None
            assert (
                await client.routes.delete_project("p", query={"is_recursive": True})
                == result
            )

    _contracts.validate("gateway", "project_delete_result", result)
    with endpoint(respond) as (url, _):
        with Client.gateway(url) as client:
            assert client.routes.delete_project("p") is None
            assert (
                client.routes.delete_project("p", query={"is_recursive": "true"})
                == result
            )
        asyncio.run(delete_async(url))


def test_session_create_sends_gateway_project_options():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path) == ("POST", "/v1/sessions")
        options = json.loads(body)
        _contracts.validate("gateway", "session_create_request", options)
        assert options == {"root": "/project", "channel": "app"}
        return 201, {"id": "created"}

    async def create_async(url):
        async with AsyncClient.gateway(url):
            options = await aio.Session.options("/project")
            assert (await aio.Session.create(**options)).id == "created"

    with endpoint(respond) as (url, _):
        with Client.gateway(url):
            assert Session.create(**Session.options("/project")).id == "created"
        asyncio.run(create_async(url))


def test_session_alert_sends_question_filter():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path) == ("GET", "/v1/sessions/session/alert?reason=question")
        return 200, {"reason": "question"}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert client.routes.get_session_alert("session", reason="question") == {
            "reason": "question"
        }


def test_task_accepts_owner_ended_cancellation():
    task = json.loads(
        (CONTRACT / "fixtures/task-owner-ended.json").read_text(encoding="utf-8")
    )
    Draft202012Validator(_contracts.schema("task")).validate(task)
    assert task["cancel_reason"] == "owner_ended"
