import os

from blockether import vis
from blockether.vis import _binding

ext = vis.Extension(prompt="Keep the instructions from the worker binding.")
ext.grant("${root}/notes.txt", "read", reason="Read the test notes.")
ordinary = ext.setting("fixture_service_mode")


def read_local(root):
    assert root.endswith("/project"), root
    return "yes"


def write_local(_root, _value):
    raise AssertionError("Reading a setting must not write it.")


external = ext.setting("fixture_service_external", read=read_local, write=write_local)


@ext.tool
async def write():
    note = vis.Attachment.publish("notes.txt")
    data = vis.Attachment.publish(b"Keep this message.", filename="message.tsv")
    view = vis.View.open("Extension proof", vis.ui.paragraph("message", "View from the extension."))
    vis.state.set("attachment", data.id)
    assert external.get() is True
    return {"text": note.read().decode(), "id": data.id, "view": view.id,
            "media_type": data.media_type, "mode": ordinary.get(), "pid": os.getpid(),
            "provider_proof": f"Provider seen by the extension: {vis.context.provider()}"}


@ext.tool
async def read():
    snapshot = vis.context.routes().get_session_context(vis.Session.current().id)
    assert snapshot["session_utilization"]["latest_measured_input_tokens"] == 30, snapshot
    item = vis.Attachment.get(vis.state.get("attachment"))
    return {"text": item.read().decode(), "id": item.id, "mode": ordinary.get(), "pid": os.getpid()}


@ext.tool
async def upload():
    item = vis.Attachment.upload(b"Use this file in a later turn.", filename="staged note.txt", media_type="text/plain")
    return {"upload": item.id, "filename": item.filename, "media_type": item.media_type, "size": item.size}


@ext.tool(name="open-signal")
async def open_signal():
    # Use the service receipt to leave a stream open after this call returns.
    invoke = _binding.current.get().backend._invoke
    handle = invoke("bus-subscribe", {"op": "open", "pattern": "proof.*"})["id"]
    assert vis.events.publish("proof.signal", {"text": "Signal reached its owner."}) == 1
    signal = invoke("bus-subscribe", {"op": "poll", "id": handle})["signal"]
    vis.state.set("signal", handle)
    return signal


@ext.tool(name="check-signal")
async def check_signal():
    assert vis.events.publish("proof.signal", {}) == 0
    invoke = _binding.current.get().backend._invoke
    try:
        invoke("bus-subscribe", {"op": "poll", "id": vis.state.get("signal")})
    except Exception as error:
        assert "do not own that subscription" in str(error)
        return {"text": "The signal receipt ended with its call."}
    raise AssertionError("A later call could use the receipt.")
