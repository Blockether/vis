#!/usr/bin/env python3
"""Prove MCP PKCE sign-in, a refresh and origin binding on loopback."""

import argparse
import base64
from contextlib import contextmanager
import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import runpy
import tempfile
from threading import Thread
from urllib.parse import parse_qs, urlencode, urlsplit
from urllib.request import build_opener, ProxyHandler

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))


@contextmanager
def endpoint():
    seen = []
    expected = {}
    closed = []
    sessions = []

    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def reply(self, body=None, status=200, session=None):
            content = json.dumps(body).encode() if body is not None else b""
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            if status == 401:
                self.send_header("WWW-Authenticate",
                                 f'Bearer realm="Local, fixture", resource_metadata="{origin}/metadata"')
            if session is not None:
                self.send_header("Mcp-Session-Id", session)
            self.send_header("Content-Length", str(len(content)))
            self.end_headers()
            self.wfile.write(content)

        def do_GET(self):
            if self.path == "/metadata":
                self.reply({"resource": origin + "/rpc", "authorization_servers": [origin + "/issuer"]})
            elif self.path == "/.well-known/oauth-authorization-server/issuer":
                self.reply({"issuer": origin + "/issuer", "authorization_endpoint": origin + "/authorize",
                            "token_endpoint": origin + "/token", "registration_endpoint": origin + "/register",
                            "authorization_response_iss_parameter_supported": True,
                            "token_endpoint_auth_methods_supported": [expected.get("method", "none")]})
            else:
                self.reply(status=404)

        def do_DELETE(self):
            assert self.path == "/rpc"
            assert self.headers["Authorization"] == "Bearer fixture-new-token"
            assert self.headers["MCP-Protocol-Version"] == "2025-11-25"
            session = self.headers["Mcp-Session-Id"]
            assert session in sessions and session not in closed
            closed.append(session)
            self.reply(status=204)

        def do_POST(self):
            data = self.rfile.read(int(self.headers["Content-Length"]))
            if self.path == "/register":
                body = json.loads(data)
                assert body["application_type"] == "native" and body["token_endpoint_auth_method"] == "none", body
                assert body["scope"] == "read" and len(body["redirect_uris"]) == 1, body
                expected["registered_redirect"] = body["redirect_uris"][0]
                seen.append("registration")
                self.reply({"client_id": "mcp-test-dynamic"}, status=201)
                return
            if self.path == "/token":
                fields = {k: v[0] for k, v in parse_qs(data.decode()).items()}
                seen.append(fields["grant_type"])
                assert fields["client_id"] == expected.get("client", "mcp-test-client")
                assert fields["resource"] == origin + "/rpc"
                if expected.get("method") == "client_secret_basic":
                    value = base64.b64encode(b"mcp-test-client:synthetic%3Avalue%2B1").decode()
                    assert self.headers["Authorization"] == "Basic " + value
                    assert "client_secret" not in fields
                elif expected.get("method") == "client_secret_post":
                    assert self.headers.get("Authorization") is None
                    assert fields["client_secret"] == "synthetic:value+1"
                else:
                    assert self.headers.get("Authorization") is None and "client_secret" not in fields
                if fields["grant_type"] == "authorization_code":
                    digest = base64.urlsafe_b64encode(hashlib.sha256(fields["code_verifier"].encode()).digest())
                    assert fields["code"] == "fixture-code" and fields["redirect_uri"] == expected["redirect"]
                    assert digest.decode().rstrip("=") == expected["challenge"]
                    self.reply({"access_token": "fixture-old-token", "refresh_token": "fixture-refresh", "expires_in": 1})
                else:
                    assert fields["grant_type"] == "refresh_token" and fields["refresh_token"] == "fixture-refresh"
                    self.reply({"access_token": "fixture-new-token", "token_type": "Bearer", "expires_in": 3600})
                return
            if self.path == "/other":
                assert self.headers.get("Authorization") is None
                seen.append("different-resource")
                self.reply(status=401)
                return
            assert self.path == "/rpc"
            if self.headers.get("Authorization") != "Bearer fixture-new-token":
                self.reply(status=401)
                return
            request = json.loads(data)
            if "id" not in request:
                self.reply(status=202)
                return
            result = {"protocolVersion": "2025-11-25", "capabilities": {"tools": {}}}
            if request["method"] == "tools/list":
                result = {"tools": []}
            session = None
            if request["method"] == "initialize":
                session = f"fixture-{len(sessions) + 1}"
                sessions.append(session)
            self.reply({"jsonrpc": "2.0", "id": request["id"], "result": result}, session=session)

    with ThreadingHTTPServer(("127.0.0.1", 0), Handler) as http:
        origin = f"http://127.0.0.1:{http.server_port}"
        server = Thread(target=http.serve_forever)
        server.start()
        try:
            yield origin, seen, expected, sessions, closed
        finally:
            http.shutdown()
            server.join(timeout=3)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.text_only = True
    with tempfile.TemporaryDirectory(prefix="vg-mcp-oauth-") as temp, endpoint() as (origin, seen, expected, sessions, closed):
        args.config = f"""providers:
  - id: fixture
    api_style: openai-compatible-chat
    base_url: {origin}/v1
    api_key: loopback-fixture
    models:
      - name: fixture-chat
"""
        state = Path(temp) / "state"
        with LIVE["gateway"](args, state, state.parent / "user",
                             extra_env={"VIS_TEST_MCP_CLIENT_SECRET": "synthetic:value+1"}) as host:
            collection = "/v1/mcp/servers"
            path = collection + "/fixture"
            spec = {"transport": "streamable_http", "url": origin + "/rpc",
                    "auth": {"client_id": "mcp-test-client", "scope": "read"}}
            host.send(collection, {"name": "fixture", "server": spec})
            probe = host.send(collection + "/actions/test", {"name": "fixture", "server": spec})
            assert probe["needs_auth"] and not probe["is_connected"], probe
            for mode in ("app", "loopback"):
                start = host.send(path + "/auth/start", {"callback_mode": mode})
                assert start["status"] == "pending" and start["kind"] == "pkce", start
                query = {k: v[0] for k, v in parse_qs(urlsplit(start["url"]).query).items()}
                assert query["code_challenge_method"] == "S256" and query["scope"] == "read", query
                expected.update(redirect=start["redirect_uri"], challenge=query["code_challenge"])
                flow = {"flow_id": start["flow_id"]}
                callback = {"code": "fixture-code", "state": query["state"], "iss": origin + "/issuer"}
                if mode == "app":
                    bad = start["redirect_uri"] + "?" + urlencode({**callback, "state": "wrong"})
                    try:
                        host.send(path + "/auth/complete", {**flow, "input": bad})
                    except RuntimeError as err:
                        assert "HTTP 400" in str(err), err
                    else:
                        raise AssertionError("Accepted the wrong state.")
                    good = start["redirect_uri"] + "?" + urlencode(callback)
                    assert host.send(path + "/auth/complete", {**flow, "input": good})["status"] == "ok"
                else:
                    good = start["redirect_uri"] + "?" + urlencode(callback)
                    with build_opener(ProxyHandler({})).open(good, timeout=5) as response:
                        assert response.status == 200
                assert host.send(path + "/auth/poll", flow)["status"] == "ok"
                if mode == "loopback":
                    assert prior_session in closed, "The old authenticated session was not deleted."
                active = host.send(path + "/actions/start", {})
                assert active["is_connected"] and active["is_authorized"], active
                prior_session = sessions[-1]
                assert host.send(collection)["servers"][0]["is_authorized"]
                receipt = state / "mcp-tokens/fixture.json"
                assert receipt.is_file() and receipt.stat().st_mode & 0o077 == 0
            assert seen == ["authorization_code", "refresh_token"] * 2, seen
            host.send(collection, {"name": "fixture", "server": {**spec, "url": origin + "/other"}})
            row = host.send(path + "/actions/start", {})
            assert not row["is_connected"] and not row["is_authorized"] and seen[-1] == "different-resource", (row, seen)
            assert not host.send(path + "/auth/logout", {})["is_authorized"] and not receipt.exists()
            project = host.send("/v1/projects/actions/ensure", {"root": str(state.parent), "name": "MCP proof"})
            target = {"scope": "project", "target_id": project["id"]}
            scoped_path = collection + "/scoped"
            dynamic = {**spec, "auth": {"scope": "read"}}
            host.send(collection, {**target, "name": "scoped", "server": dynamic})
            start = host.send(scoped_path + "/auth/start", {**target, "callback_mode": "app"})
            query = {k: v[0] for k, v in parse_qs(urlsplit(start["url"]).query).items()}
            expected.update(redirect=start["redirect_uri"], challenge=query["code_challenge"], client=query["client_id"])
            assert expected["client"] == "mcp-test-dynamic" and seen[-1] == "registration", (query, seen)
            assert expected["registered_redirect"] == expected["redirect"]
            fields = urlencode({"code": "fixture-code", "state": query["state"], "iss": origin + "/issuer"})
            complete = {"flow_id": start["flow_id"], "input": start["redirect_uri"] + "?" + fields}
            assert host.send(scoped_path + "/auth/complete", complete)["status"] == "ok"
            visible = host.send(collection + "?" + urlencode(target))["servers"]
            assert next(row for row in visible if row["name"] == "scoped")["is_authorized"]
            assert not host.send(scoped_path + "/auth/logout", target)["is_authorized"]
            expected["client"] = "mcp-test-client"
            confidential = {**spec, "auth": {**spec["auth"], "client_secret": "${VIS_TEST_MCP_CLIENT_SECRET}"}}
            host.send(collection, {"name": "confidential", "server": confidential})
            path = collection + "/confidential"
            for method in ("client_secret_basic", "client_secret_post"):
                expected["method"] = method
                start = host.send(path + "/auth/start", {"callback_mode": "app"})
                query = {k: v[0] for k, v in parse_qs(urlsplit(start["url"]).query).items()}
                assert "client_secret" not in query
                expected.update(redirect=start["redirect_uri"], challenge=query["code_challenge"])
                fields = urlencode({"code": "fixture-code", "state": query["state"], "iss": origin + "/issuer"})
                complete = {"flow_id": start["flow_id"], "input": start["redirect_uri"] + "?" + fields}
                assert host.send(path + "/auth/complete", complete)["status"] == "ok"
                active = host.send(path + "/actions/start", {})
                assert active["is_connected"], active
                assert seen[-2:] == ["authorization_code", "refresh_token"], seen
                receipt = state / "mcp-tokens/confidential.json"
                assert "synthetic:value+1" not in receipt.read_text()
                active_session = sessions[-1]
                assert not host.send(path + "/auth/logout", {})["is_authorized"]
                assert active_session in closed, "Logout did not delete the authenticated session."
            # The same endpoint and name must not transfer a token to a new owner.
            group = host.send("/v1/session-groups", {"project_id": project["id"], "name": "MCP proof"})
            group_target = {"scope": "group", "target_id": group["id"]}
            sid = host.send("/v1/sessions", {"channel": "tui", "root": str(state.parent)})["id"]
            session_target = {"scope": "session", "target_id": sid}
            literal = {**spec, "auth": {**spec["auth"], "client_secret": "synthetic:value+1"}}
            path = collection + "/private"
            targets = [target, group_target, session_target]

            def scoped_row(scope):
                rows = host.send(collection + "?" + urlencode(scope))["servers"]
                return next(row for row in rows if row["name"] == "private")

            for scope in targets:
                saved = host.send(collection, {**scope, "name": "private", "server": literal})
                assert "synthetic:value+1" not in json.dumps(saved)
                assert not scoped_row(scope)["is_authorized"], scope

            expected["method"] = "client_secret_post"
            for i, scope in enumerate(targets):
                start = host.send(path + "/auth/start", {**scope, "callback_mode": "app"})
                query = {k: v[0] for k, v in parse_qs(urlsplit(start["url"]).query).items()}
                assert "client_secret" not in query
                expected.update(redirect=start["redirect_uri"], challenge=query["code_challenge"])
                fields = urlencode({"code": "fixture-code", "state": query["state"], "iss": origin + "/issuer"})
                complete = {"flow_id": start["flow_id"], "input": start["redirect_uri"] + "?" + fields}
                assert host.send(path + "/auth/complete", complete)["status"] == "ok"
                assert [scoped_row(t)["is_authorized"] for t in targets] == [n <= i for n in range(3)]

            assert not (state / "mcp-tokens/private.json").exists()
            assert len(list((state / "mcp-tokens").glob("*.scoped.json"))) == 3
            assert not host.send(path + "/auth/logout", group_target)["is_authorized"]
            assert [scoped_row(t)["is_authorized"] for t in targets] == [True, False, True]
    print("The MCP gateway signed in, refreshed and kept tokens on their approved resource.")


if __name__ == "__main__":
    main()
