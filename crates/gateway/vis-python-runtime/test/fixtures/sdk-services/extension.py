from blockether import vis
from blockether.vis import aio
from blockether.vis.errors import NotBound

ext = vis.Extension()
enabled = ext.setting("enabled")

try:
    vis.state.get("message")
except NotBound:
    pass
else:
    raise AssertionError("Bind must not have service authority.")


@ext.tool
async def save(message: str) -> dict:
    vis.state.update({"message": message, "count": 0})
    attachment = vis.Attachment.publish(message.encode(), filename="message.txt")
    source = vis.Attachment.publish("notes.txt")
    return {
        "enabled": enabled.get(),
        "label": vis.context.env("VIS_PACKAGE_LABEL"),
        "private": vis.context.env("VIS_PACKAGE_HIDDEN", "hidden"),
        "bytes": vis.Attachment.get(attachment.id).read().decode(),
        "files": [row.filename for row in vis.Attachment.list()],
        "source": source.read().decode(),
        "session": vis.Session.current().id,
    }


@ext.tool
async def load() -> dict:
    message = await aio.state.pop("message", "absent")
    pairs = await aio.state.items()
    await aio.state.clear()
    return {"message": message, "items": pairs, "keys": await aio.state.keys()}
