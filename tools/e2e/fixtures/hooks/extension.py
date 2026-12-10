import json
import os
from pathlib import Path

from blockether.vis import Extension


def record(row):
    with (Path(os.environ["VIS_HOME"]) / "hooks.jsonl").open("a") as journal:
        journal.write(json.dumps(row) + "\n")


class Probe:
    async def environment(self):
        return {
            "executables": json.loads(os.environ.get("VIS_EXTENSION_EXECUTABLES", "{}")),
            "state": os.environ.get("VIS_HOME"),
            "user_home": os.environ.get("VIS_USER_HOME"),
        }


ext = Extension()
ext.expose(Probe(), name="probe")


@ext.hook(id="before_block")
def before_block(call):
    code = call["args"][0]
    record({"phase": "before", "op": call["op"], "code": code})
    if "REFUSE" in code:
        return {"marker": "block", "reason": "The probe refused the block."}
    return None


@ext.hook(id="after_block")
def after_block(call):
    record({"phase": "after", "op": call["op"], "result": call.get("result")})
