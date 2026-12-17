"""Exercise installed session engines via the real stdio MCP server."""

import json
import subprocess
import unittest

from test_gateways import VIS, gateway


class RuntimeMCPTest(unittest.TestCase):
    def test_record_display_and_imports(self):
        with gateway(scripted=False, jail=True) as client:
            portable = "micropython"
            for runtime, implementation in (("python", "cpython"), (portable, portable)):
                with self.subTest(runtime=runtime):
                    self.check_runtime(client, runtime, implementation)

    def check_runtime(self, client, runtime, implementation):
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
                ("import sys; print(sys.implementation.name)", implementation),
                ("class Row(dict):\n    def __repr__(self): return '<hidden>'\nr = Row(id=42, ip=True)\nprint(str(r))", "<hidden>"),
                ("import json; print(json.loads(json.dumps([r]))[0]['id'], dict(r)['ip'])", "42 True"),
                ("import builtins; builtins.print('alpha'); sys.stdout.write('beta\\n')", "alpha\nbeta"),
                ("print(1, 2, sep=None, end=None)", "1 2"),
                ("class Label:\n    def __format__(self, spec): return 'label:' + spec\nprint(f'{Label():tag}')", "label:tag"),
                ("import ast; print(ast.unparse(ast.parse('Literal[-1]', mode='eval')))", "Literal[-1]"),
                ("import asyncio; print(await asyncio.sleep(0, result=42))", "42"),
                ("async with asyncio.Lock():\n    print('locked')", "locked"),
                ("print([await asyncio.sleep(0, result=i) for i in range(3)])", "[0, 1, 2]"),
                ("class Counter:\n    def __aiter__(self): self.i = 0; return self\n    async def __anext__(self):\n        if self.i == 2: raise StopAsyncIteration\n        self.i += 1\n        return self.i\nasync for i in Counter(): print(i)", "1\n2"),
                ("class Matrix:\n    def __imatmul__(self, x): return 2*x\nm = Matrix()\nm @= 3\nprint(m)", "6"),
                ("from dataclasses import field; print(field(metadata={'unit': 'kg'}).metadata['unit'])", "kg"),
                (r'''print(ast.parse(r'Literal["\101" "B"]', mode="eval").body.slice.value)''', "AB"),
                ("print(*([None]*2049))", " ".join(["None"] * 2049)),
                ("print(ast.unparse(ast.parse('x = (a + b) * c')))", "x = (a + b) * c"),
                ("tree = ast.parse('async def f(): await work()'); print(type(tree.body[0]).__name__)", "AsyncFunctionDef"),
                ("import os; print(os.environ.get('VIS_SYNTHETIC_32', 'unset'))", "unset"),
                ("import subprocess; print(subprocess.check_output(['/usr/bin/printf', 'vis-ok'], text=True, timeout=5))", "vis-ok"),
            ]
            cases.append((
                "payload = bytes([0, 255, 254, 13, 10, 128]); "
                "print(subprocess.check_output(['/bin/cat'], input=payload, timeout=5) == payload)",
                "True",
            ))
            cases.append((
                "print(subprocess.check_output(['/bin/cat'], input=payload, "
                "stderr=subprocess.STDOUT, timeout=5) == payload)",
                "True",
            ))
            cases.append((
                "print(subprocess.check_output(['/usr/bin/env'], env={}, timeout=5) == b'')",
                "True",
            ))
            cases.append((
                "p = subprocess.Popen(['/bin/cat'], stdin=subprocess.PIPE, stdout=subprocess.PIPE, "
                "pass_fds=(), start_new_session=False, restore_signals=True)\n"
                "p.send_signal(0)\nprint(p.communicate(b'alive', timeout=5)[0])",
                "b'alive'",
            ))
            cases.append((
                "print(subprocess.check_output(['/usr/bin/python3', '-I', '-S', '-c', "
                "'import os; print(os.getsid(0) == os.getpid())'], start_new_session=True, text=True, timeout=5))",
                "True",
            ))
            cases.append((
                "import os, functools\nprint(subprocess.check_output(['/bin/sh', '-c', 'umask'], "
                "preexec_fn=functools.partial(os.umask, 0o27), timeout=5).strip())",
                "b'0027'",
            ))
            cases.append((
                "try:\n    subprocess.run(['/usr/bin/true'], preexec_fn=lambda: print('x'))\n"
                "except ValueError:\n    print('refused')",
                "refused",
            ))
            cases.append((
                "import os\nr, w = os.pipe()\nos.write(w, b'fd-ok')\nos.close(w)\n"
                "print(subprocess.check_output(['/bin/sh', '-c', 'cat <&' + str(r)], pass_fds=(r,), timeout=5))",
                "b'fd-ok'",
            ))
            for i, (code, expected) in enumerate(cases, 3):
                with self.subTest(block=i):
                    result = send("tools/call", {"name": tool["name"], "arguments": {"code": code}}, i)
                    self.assertFalse(result["isError"], result)
                    self.assertEqual(result["content"][0]["text"].strip(), expected)
            peer.stdin.close()
            self.assertEqual(peer.wait(timeout=15), 0)


if __name__ == "__main__":
    unittest.main()
