"""Public SDK operations used by scripts and extensions."""

import asyncio
import base64
import json
import sys

import pytest
from blockether.vis import (
    AsyncClient,
    Attachment,
    Client,
    aio,
    context,
    errors,
    machine,
    types,
)
from test_client import compatible, endpoint


def _response(method, path, body):
    if method == "GET" and path == "/v1/sessions/one":
        return 200, {"id": "one"}
    if method == "GET" and path == "/v1/proxy":
        return 200, {
            "is_enabled": True,
            "host": "untrusted.example",
            "port": 8888,
            "allowed_domains": ["example.org"],
            "denied_domains": ["private.example.org"],
            "ports": [443],
        }
    if method == "POST" and path.startswith("/v1/sessions/one/attachments?"):
        return 201, {"upload_id": "upload", "size": len(body)}
    return compatible(method, path, body)


@pytest.mark.parametrize("is_async", [False, True])
def test_bound_routes_and_gateway_owner(is_async):
    async def run_async(url):
        async with AsyncClient.gateway(url, name="reporter") as client:
            assert (await aio.context.routes().get_session("one"))["id"] == "one"
            assert aio.context.routes() is client.routes

    with endpoint(_response) as (url, calls):
        if is_async:
            asyncio.run(run_async(url))
        else:
            with Client.gateway(url, name="reporter") as client:
                assert context.routes().get_session("one")["id"] == "one"
                assert context.routes() is client.routes

    registration = next(
        body
        for method, path, _, body in calls
        if (method, path) == ("POST", "/v1/clients")
    )
    assert json.loads(registration)["name"] == "reporter"
    with pytest.raises(errors.NotBound):
        context.routes()


@pytest.mark.parametrize("is_async", [False, True])
def test_bound_routes_over_stdio(tmp_path, is_async):
    from blockether.vis import contracts

    protocol = contracts.definition(
        "gateway", "handshake", "properties", "protocol", "const"
    )
    code = f"""
import base64, json, sys
print(json.dumps({{'protocol': {protocol!r}}}), flush=True)
for line in sys.stdin:
    frame = json.loads(line)
    if frame['route'] == '/v1/clients':
        answer = {{'client_id': 'lease'}}
    else:
        answer = {{'id': frame['route'].rsplit('/', 1)[-1]}}
    content = base64.b64encode(json.dumps(answer).encode()).decode()
    print(json.dumps({{'status': 200, 'content': content}}), flush=True)
"""
    command = [sys.executable, "-c", code]

    async def run_async():
        async with AsyncClient.stdio(executable=command, root=tmp_path):
            return await aio.context.routes().get_session("one")

    if is_async:
        answer = asyncio.run(run_async())
    else:
        with Client.stdio(executable=command, root=tmp_path):
            answer = context.routes().get_session("one")
    assert answer["id"] == "one"


@pytest.mark.parametrize("is_async", [False, True])
def test_uploaded_attachment_exposes_its_size(is_async):
    data = b"contents"

    async def run_async(url):
        async with AsyncClient.gateway(url) as client, client.bind(session="one"):
            return await aio.Attachment.upload(
                data, filename="f.txt", media_type="text/plain"
            )

    with endpoint(_response) as (url, _):
        if is_async:
            upload = asyncio.run(run_async(url))
        else:
            with Client.gateway(url) as client, client.bind(session="one"):
                upload = Attachment.upload(
                    data, filename="f.txt", media_type="text/plain"
                )
    assert upload.size == len(data)


@pytest.mark.parametrize("is_async", [False, True])
def test_gateway_proxy_uses_origin_and_refuses_uncovered_links(is_async):
    async def run_async(url):
        async with AsyncClient.gateway(url, token="fictitious") as client:
            return await client.proxy()

    with endpoint(_response) as (url, _):
        if is_async:
            proxy = asyncio.run(run_async(url))
        else:
            with Client.gateway(url, token="fictitious") as client:
                proxy = client.proxy()

    assert isinstance(proxy, types.GatewayProxy)
    assert proxy.proxy_for("https://example.org/paper") == proxy.url
    assert proxy.host == "127.0.0.1"
    assert proxy.proxy_for("https://private.example.org/paper") is None
    assert "fictitious" not in repr(proxy)


@pytest.mark.parametrize("is_async", [False, True])
def test_proxy_without_token_does_not_connect(is_async):
    async def run_async(url):
        client = AsyncClient.gateway(url)
        try:
            await client.proxy()
        finally:
            await client.aclose()

    with endpoint(_response) as (url, calls), pytest.raises(ValueError, match="token"):
        if is_async:
            asyncio.run(run_async(url))
        else:
            client = Client.gateway(url)
            try:
                client.proxy()
            finally:
                client.close()
    assert not calls


def test_contract_validation_reads_a_root_and_a_nested_definition():
    from blockether.vis import contracts

    payload = {"error": {"type": "missing", "message": "Not found"}}
    assert (
        contracts.validate("gateway", payload, definition="error_response") is payload
    )
    with pytest.raises(ValueError, match="missing"):
        contracts.validate("gateway", {"error": {}}, definition="error_response")
    table = contracts.schema("sdk")["x-vis-sdk"]
    assert contracts.validate("sdk", table) is table
    with pytest.raises(ValueError):
        contracts.validate("sdk", {})

    nested = contracts.definition("view", "picture", "properties", "data")
    nested.clear()
    assert contracts.definition("view", "picture", "properties", "data")


def test_contract_sizes_measure_the_decoded_preview_bytes():
    from blockether.vis import contracts

    wav = b"RIFF" + bytes(4) + b"WAVE"
    image = base64.b64encode(b"picture").decode()
    node = {
        "type": "diff",
        "previews": [
            {"node": {"type": "media", "data": base64.b64encode(wav).decode()}},
            {"node": {"type": "image", "data": image, "before": {"data": image}}},
        ],
    }
    assert contracts.media_type(wav, "audio") == "audio/wav"
    assert contracts.node_media_bytes(node) == len(wav)
    assert contracts.node_picture_bytes(node) == 2 * len(b"picture")


def test_installer_refuses_automatic_download_when_disabled(tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("VIS_HOME", str(tmp_path))
    monkeypatch.setenv("PATH", "")
    monkeypatch.setenv("VIS_NO_AUTO_INSTALL", "1")
    with pytest.raises(errors.InstallError, match="VIS_NO_AUTO_INSTALL"):
        machine.ensure_installed()
    with pytest.raises(errors.InstallError, match="VIS_NO_AUTO_INSTALL"):
        asyncio.run(aio.machine.ensure_installed())
