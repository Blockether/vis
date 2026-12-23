# Python SDK basics

The Python SDK runs a local Vis agent or connects to a gateway. Scripts and extensions share
operation names and result types.

- [Python API reference](https://vis.blockether.com/python-sdk-api/) (classes, methods, signatures,
  and annotations from `main`, sometimes ahead of PyPI)
- [OpenAPI for other languages](index.md#build-in-any-language)

Import response types from `blockether.vis.types`. For Private Spaces, use the
[local `Space` API](sessions-api.md#organize-sessions-into-private-spaces).

## Install the SDK

Use Python 3.12 or newer on Linux or macOS.

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install --upgrade 'vis-agent>=0.10.0'
```

To test a source build, run `uv pip install "$(tools/sdk-source)"` from the Vis checkout instead.

Gateway clients need only the package. Configure a [provider and model](configuration.md) before
paid model calls and an [access policy](jail.md) before file reads.

### The first start of a local agent

| First start | What happens |
| --- | --- |
| Missing engine | The SDK downloads the matching release to `~/.vis/sdk` and verifies its checksums. Allow about 420 MB. Set `VIS_NO_AUTO_INSTALL=1` to skip, or [install it in advance](configuration-api.md#install-the-engine-from-python). |
| Extension setup | The engine prepares Python extensions. The SDK raises `errors.VisTimeout` if startup exceeds `startup_timeout` (default 120 seconds). Increase it on `Client.local()`. |

## Run a local agent

```python
# local_task.py
import json

from blockether.vis import Agent


def main():
    with Agent(project=".") as agent:
        result = agent.run("Summarize this project without changing files.")
        print(f"Session: {agent.session.id}")
        print(f"Status: {result['status']}")
        print(json.dumps(result["content"], indent=2))


if __name__ == "__main__":
    main()
```

Entering the `Agent()` context starts or reuses the shared local gateway (`Client.local()`). Exiting
stops it when no other program uses it, and keeps file changes.

Use `AsyncAgent` in an event loop.

```python
from blockether.vis import AsyncAgent


async def summarize():
    async with AsyncAgent(project=".") as agent:
        result = await agent.run("Summarize this project without changing files.")
        session = await agent.session
        print(session.id, result["status"])
```

### Get a validated result

Pass a Pydantic model as `response_model` to validate the answer before it returns.
[Handle validation errors](#handle-invalid-answers).

```python
# structured_quote.py
from pydantic import BaseModel, Field

from blockether.vis import Agent


class Quote(BaseModel):
    cents: int = Field(ge=0)
    express: bool


def quote_delivery(agent: Agent) -> Quote:
    return agent.run(
        "For a 1000 gram parcel, quote 1200 cents with express false. "
        "Do not inspect or change files.",
        response_model=Quote,
    )


def main():
    with Agent(project=".") as agent:
        quote = quote_delivery(agent)
        print(quote.cents, quote.express)


if __name__ == "__main__":
    main()
```

With `AsyncAgent`, call `await agent.run(request, response_model=Quote)`.

### Give the agent your functions

An `Extension` in `extensions` exposes tools that run in your process and can use your objects.

```python
# delivery_task.py
from __future__ import annotations

from blockether.vis import Agent, Extension, activity


def quote_activity(*, phase, result, **_):
    if phase != "success":
        return None
    return activity.ActivityPresentation("Quote delivery", f"{result} cents")


def make_delivery_extension(quoted_weights: list[int]) -> Extension:
    ext = Extension(
        "delivery",
        description="Calculate delivery prices.",
        prompt="Use delivery_quote for delivery prices.",
    )

    @ext.tool(
        activity=activity.Activity(
            label="Quote delivery", show_start=False, render=quote_activity
        )
    )
    def delivery_quote(weight_grams: int, *, express: bool = False) -> int:
        """Return a delivery price in cents and remember the quoted weight.

        Charge 500 cents plus 100 per started kilogram. Express delivery adds 500 cents.
        Reject a weight of zero or less. Save each valid weight in memory.
        """
        if weight_grams <= 0:
            raise ValueError("weight_grams must be positive")
        quoted_weights.append(weight_grams)
        kilograms = (weight_grams + 999) // 1000
        return 500 + 100 * kilograms + (500 if express else 0)

    return ext


def quote_delivery(agent: Agent) -> dict:
    result = agent.run(
        "Use delivery_quote to quote express delivery for a 1200-gram parcel. "
        "Report the returned price in cents."
    )
    print("Status:", result["status"])
    print(agent.session.transcript(format="md").content.decode())
    return result


def main():
    quoted_weights = []
    extension = make_delivery_extension(quoted_weights)
    with Agent(extensions=[extension]) as agent:
        quote_delivery(agent)
    print("Quoted weights:", quoted_weights)


if __name__ == "__main__":
    main()
```

In `AsyncAgent(extensions=[extension])`, use `await agent.run(...)` and `await agent.session`.

### Refuse a tool call from your application

Add [`@ext.hook(when="before", op=...)`](extension-api.md#op-hooks) to the agent's extension. Return
`hooks.block(reason)`.

### Handle invalid answers

After `max_corrections` failed retries, catch and inspect `errors.StructuredOutputError`. Retrying
can cost model tokens.

## Connect to a gateway and run a task

Set environment variables `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`, and `VIS_PROJECT_ROOT`. Use a
gateway path and keep the token out of code.

```python
# gateway_task.py
import json
import os

from blockether.vis import Agent, Client


def main():
    with Client.gateway(
        os.environ["VIS_GATEWAY_URL"],
        token=os.environ["VIS_GATEWAY_TOKEN"],
    ) as client:
        with Agent(
            project=os.environ["VIS_PROJECT_ROOT"],
            client=client,
        ) as agent:
            result = agent.run("Summarize this project without changing files.")
            print(f"Session: {agent.session.id}")
            print(f"Status: {result['status']}")
            print(json.dumps(result["content"], indent=2))


if __name__ == "__main__":
    main()
```

Context exit disconnects the client and leaves the gateway running.

For a coroutine, use `AsyncClient` and `AsyncAgent`.

```python
import os

from blockether.vis import AsyncAgent, AsyncClient


async def main():
    async with AsyncClient.gateway(
        os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]
    ) as client:
        async with AsyncAgent(os.environ["VIS_PROJECT_ROOT"], client=client) as agent:
            result = await agent.run("Summarize this project without changing files.")
            print((await agent.session).id, result["status"])
```

### Share one local gateway between your programs

| Call or option | Effect |
| --- | --- |
| `Client.local(name="release-review")` | Starts or reuses a local SDK gateway. The name identifies stored client state and data. |
| `client.shutdown()` | Stops the shared gateway. Call only once all programs are done. |
| `timeout` on `Client.gateway` or `Client.local` | Seconds. Default 30. |
| `Client.gateway(url, name=...)` or `AsyncClient.gateway(url, name=...)` | Sets the SDK owner for calls such as `state.set` when no extension owns them. |

## List sessions and follow events

| Call | Effect |
| --- | --- |
| `Session.list(limit=10)` | Returns `sessions` and `next_cursor` on a connected client. |
| `Session.get(id)` | Opens a saved session. |
| `session=` or `client.bind(session=session)` | Selects a session for one call or sets the default. |

```python
from blockether.vis import Client, Session, fs

with Client.local() as client:
    for session in Session.list(limit=10)["sessions"]:
        print(session.id)
    session = Session.create()
    with client.bind(session=session):
        print(fs.exists("TODO.md"))
```

Use entities with their own client. Missing bindings raise `errors.NotBound` for a client or
`errors.NoSession` for a session. [Inspect turns and follow events](sessions-api.md).

## Use the async SDK

Use `AsyncClient` with `blockether.vis.aio`. Await I/O and read streams with `async for`.

```python
import asyncio
from blockether.vis import AsyncClient, aio

async def main():
    async with AsyncClient.local() as client:
        session = await aio.Session.create()
        async with client.bind(session=session):
            print(await aio.fs.exists("TODO.md"))

asyncio.run(main())
```
