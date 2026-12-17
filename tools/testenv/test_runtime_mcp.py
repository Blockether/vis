"""Exercise installed session engines via the real stdio MCP server."""

import json
import subprocess
import unittest

from test_gateways import VIS, gateway


class RuntimeMCPTest(unittest.TestCase):
    def test_record_display_and_imports(self):
        with gateway() as client:
            for runtime in ("python", "micropython"):
                with self.subTest(runtime=runtime):
                    self.check_runtime(client, runtime)

    def check_runtime(self, client, runtime):
        env = dict(client.env, VIS_GATEWAY_URL=client.address,
                   VIS_GATEWAY_TOKEN=client.token.read_text().strip())
        with subprocess.Popen([VIS, "--runtime", runtime, "mcp", "serve"],
                              cwd=client.project, env=env, text=True, stdin=subprocess.PIPE,
                              stdout=subprocess.PIPE) as peer:
            def send(method, params, number=None):
                row = {"jsonrpc": "2.0", "method": method, "params": params}
                if number is not None:
                    row["id"] = number
                print(json.dumps(row), file=peer.stdin, flush=True)
                if number is not None:
                    reply = json.loads(peer.stdout.readline())
                    self.assertEqual(reply["id"], number)
                    return reply["result"]

            send("initialize", {"protocolVersion": "2025-06-18"}, 1)
            send("notifications/initialized", {})
            tool, = send("tools/list", {}, 2)["tools"]
            self.assertEqual(tool["inputSchema"]["required"], ["code"])
            cases = [
                ("import sys; print(sys.implementation.name)", "cpython" if runtime == "python" else runtime),
                ("class Row(dict):\n    def __repr__(self): return '<hidden>'\nr = Row(id=42, ip=True)\nprint(str(r))", "<hidden>"),
                ("import json; print(json.loads(json.dumps([r]))[0]['id'], dict(r)['ip'])", "42 True"),
                ("import builtins; builtins.print('alpha'); sys.stdout.write('beta\\n')", "alpha\nbeta"),
                ("print(1, 2, sep=None, end=None)", "1 2"),
                ("class Label:\n    def __format__(self, spec): return 'label:' + spec\nprint(f'{Label():tag}')", "label:tag"),
                ("import ast; print(ast.unparse(ast.parse('Literal[-1]', mode='eval')))", "Literal[-1]"),
            ]
            for i, (code, expected) in enumerate(cases, 3):
                with self.subTest(block=i):
                    result = send("tools/call", {"name": tool["name"], "arguments": {"code": code}}, i)
                    self.assertFalse(result["isError"], result)
                    self.assertEqual(result["content"][0]["text"].strip(), expected)
            peer.stdin.close()
            self.assertEqual(peer.wait(timeout=15), 0)


if __name__ == "__main__":
    unittest.main()
