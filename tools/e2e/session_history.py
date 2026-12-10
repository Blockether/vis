"""Read session history through real leader and subagent workers."""


class History:
    def __init__(self):
        self.target = None
        self.leader = None
        self.enabled = False
        self.sent = set()

    def reply(self, body, tool):
        users = [str(row["content"]) for row in body["messages"] if row["role"] == "user"]
        child = any("Delegated task #" in text and "Read the parent's record" in text for text in users)
        lead = any("Read a saved session record" in text for text in users)
        if not (child or lead):
            return {"content": "Saved answer."}, "stop"
        role = "subagent" if child else "leader"
        if role in self.sent:
            return {"content": f"{role} verified"}, "stop"
        self.sent.add(role)

        source = f'assert session["agent"]["role"] == {role!r}\n'
        if self.enabled:
            source += f'''assert read_session()["session_id"] == session["id"]
record = read_session("vis_session_id#{self.target}", turn=1)
assert record["turn"]["answer"] == "Saved answer.", record
print("Read named session.")
'''
        elif child:
            source += f'''try:
    read_session("{self.target}", turn=1)
except RuntimeError as error:
    print("Outside session refused:", error)
else:
    raise AssertionError("The child read an unrelated session with introspection off.")
'''
        else:
            source += '''assert "read_session" not in globals()
print("Leader introspection disabled.")
'''
        if child:
            source += f'''record = read_session("{self.leader}", turn=1)
assert "Read a saved session record" in record["turn"]["user_request"], record
print("Read parent record.")
'''
        else:
            source += '''worker, = await council.run([{"task": "Read the parent's record", "role": "verify"}])
report = await worker
assert report["answer"] == "subagent verified", report
print("Child session:", worker.session_id)
'''
        return tool(f"read-saved-{role}", source)

    def check(self, host, project, session, start, completed):
        separate = project.parent / "other-project"
        separate.mkdir()
        target = session(host, separate)
        completed(host, start(host, target, "Archived peer request."), "Saved answer.")
        self.target = target.rsplit("/", 1)[1]
        for self.enabled in (True, False):
            with_setting = project / ("default" if self.enabled else "disabled")
            with_setting.mkdir()
            if not self.enabled:
                (with_setting / "vis.yml").write_text("toggles:\n  introspection: false\n")
            self.sent.clear()
            owner = session(host, with_setting)
            if self.enabled:
                code = f'print(read_session("vis_session_id#{self.target}", turn=1)["turn"]["answer"])'
                result = host.send(owner + "/run", {"code": code})
                assert not result["is_error"] and result["result"].strip() == "Saved answer.", result
                assert host.send(owner + "/turns")["turns"] == []
            self.leader = owner.rsplit("/", 1)[1]
            trace = completed(host, start(host, owner, f"Read a saved session record vis_session_id#{self.target}"),
                              "leader verified")
            parent_output = self.output(trace)
            assert ("Read named session." if self.enabled else "Leader introspection disabled.") in parent_output
            child = parent_output.split("Child session: ", 1)[1].splitlines()[0].strip()
            turns = f"/v1/sessions/{child}/turns"
            first, = host.send(turns)["turns"]
            child_trace = host.send(turns + "/" + first["turn_id"] + "?include=trace")["trace"]["iterations"]
            output = self.output(child_trace)
            assert "Read parent record." in output, output
            assert ("Read named session." if self.enabled else "Outside session refused:") in output, output

    @staticmethod
    def output(trace):
        forms = [form for row in trace for form in row.get("forms", [])]
        assert len(forms) == 1 and not forms[0].get("error"), forms
        return forms[0]["stdout"]
