"""Follow the Python pressure hint in the leader and a managed subagent."""

import ast
import json
import re


MEASURED = 380291
ROLES = ("leader", "subagent")


class CouncilFolds:
    def __init__(self):
        self.requests = {role: [] for role in ROLES}

    def reply(self, body, tool):
        messages = body["messages"]
        if not any(t["function"]["name"] == "py3" for t in body.get("tools", [])):
            return None
        users = [str(m["content"]) for m in messages if m["role"] == "user"]
        child = any("Delegated task #" in text and "Fold your own step." in text for text in users)
        role = "subagent" if child else "leader"
        requests = self.requests[role]
        requests.append(messages)
        if len(requests) == 1:
            source = ""
            if not child:
                source = '''worker, = await council.run([{"task": "Fold your own step.", "role": "research"}])
report = await worker
assert report["answer"] == "subagent finished", report
'''
            return tool(f"record-{role}", source + f'print("{role}-unfolded-evidence")')
        if len(requests) == 2:
            hint = next((text for text in users if "ACTION REQUIRED:" in text), "")
            match = re.search(r'print\(fold_session\("([^"]+)", ("[^"]+")\)\)', hint)
            if not match:
                return {"content": f"{role} received no executable fold hint"}, "stop"
            expression = match[0].replace(match[2], repr(f"{role}-saved-gist"))
            measured = f'assert session["utilization"]["latest_measured_input_tokens"] == {MEASURED}'
            return tool(f"fold-{role}", measured + "\n" + expression)
        return {"content": f"{role} finished"}, "stop"

    def check(self, host, project, session, start, completed):
        owner = session(host, project)
        completed(host, start(host, owner, "Fold a settled step together."), "leader finished")
        for role, requests in self.requests.items():
            assert len(requests) == 3, (role, len(requests))
            first, second, third = requests
            static = "\n".join(str(m["content"]) for m in first if m["role"] == "system")
            example = re.search(r'print\(fold_session\("t1/i1", "[^"]+"\)\)', static)
            assert example, (role, "Missing Python fold example in initial instructions")
            ast.parse(example[0])
            assert f"{role}-unfolded-evidence" in json.dumps(second)
            hint = str(second[-1]["content"])
            for detail in ("ACTION REQUIRED:", "names, dates, numbers", "dirty files",
                           "intended edit and test", "saved tokens"):
                assert detail in hint, (role, detail)
            assert second[-1]["role"] == "user"
            assert any(m["role"] == "user" and f"folded t1/i1 · {role}-saved-gist" in str(m["content"])
                       for m in third), role
            assert any(m["role"] == "tool" and f"folded through t1/i1 → {role}-saved-gist" in str(m["content"])
                       for m in third), role
            after = json.dumps(third)
            assert f"{role}-unfolded-evidence" not in after, role
            peer = "leader" if role == "subagent" else "subagent"
            assert f"{peer}-saved-gist" not in after and f"{peer}-unfolded-evidence" not in after, role
