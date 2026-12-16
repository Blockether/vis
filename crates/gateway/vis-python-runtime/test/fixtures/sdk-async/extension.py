import asyncio

from blockether import vis
from blockether.vis import aio

ext = vis.Extension()


@ext.tool
async def outer() -> dict:
    await aio.state.set("label", "before")
    value = await aio.tools.call("asyncpkg/inner", (), {})
    return {"nested": value, "after": await aio.state.get("label")}


@ext.tool
async def inner() -> str:
    value = await aio.state.get("label")
    await aio.state.set("label", "after")
    return value


@ext.tool
async def deferred(cancel: bool) -> dict:
    job = asyncio.create_task(aio.hitl.ask("Confirm", vis.ui.plaintext("name")))
    await asyncio.sleep(0)
    if cancel:
        job.cancel()
        try:
            await job
        except asyncio.CancelledError:
            return {"reason": "cancelled"}
    answer = await job
    return {"reason": answer.reason, "name": answer.get("name")}


@ext.tool
async def task() -> dict:
    council = await aio.Council()
    watch = await council.changed()
    waiting = asyncio.ensure_future(watch)
    await asyncio.sleep(0.25)
    assert not waiting.done()
    requested = await watch.cancel()
    try:
        await asyncio.wait_for(waiting, timeout=1)
    except asyncio.CancelledError:
        return {"requested": requested, "cancelled": watch.cancelled()}
    return {"requested": requested, "cancelled": False}
