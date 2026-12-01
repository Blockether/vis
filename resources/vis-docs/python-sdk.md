# Python SDK basics

Use the Vis SDK to embed an agent in a Python program or to work with a Vis session.
Extensions and scripts use the same operation names and result types.

## When to use

- **Your program needs a private agent.** [Let your program own a private agent](#let-your-program-own-a-private-agent).
- **Your program needs a checked result, not prose.** [Get a validated result](#get-a-validated-result).
- **Your program must use a running gateway.** [Connect to a gateway and run a task](#connect-to-a-gateway-and-run-a-task).
- **Your program already has an event loop.** [Use the async SDK](#use-the-async-sdk).
- **The agent needs a function from your program.** [Give the agent your functions](#give-the-agent-your-functions).

For a program in another language, use the [OpenAPI document](index.md#build-in-any-language).

For classes, methods, signatures and type annotations, read the
[generated Python SDK API reference](https://vis.blockether.com/python-sdk-api/). The reference
follows `main`, so it can show APIs that the newest PyPI release does not have. Import response
types from `blockether.vis.types` to annotate the data that your program reads.

## Install the SDK

Use Python 3.12 or newer on Linux or macOS:

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install --upgrade 'vis-agent>=0.8.0'
```

Before you run a model task, configure a [provider and model](configuration.md).
Model calls can cost money. Set an [access policy](jail.md) before the agent reads files.
A script that connects to a gateway needs only the Python package.

### The first start of a private agent

If no installed engine matches the SDK version, the SDK downloads the matching engine to `~/.vis/sdk`.
The copy uses about 420 MB of disk space. The SDK checks its release checksums.
Set `VIS_NO_AUTO_INSTALL=1` to turn off the download.
To prepare the engine before a script runs, [install the engine from Python](configuration-api.md#install-the-engine-from-python).

On the first start, the engine also prepares the Python extensions. If this takes more than 120 seconds,
set a longer `startup_timeout` on `Client.stdio()`. The SDK raises `errors.VisTimeout` when startup times out.

## Let your program own a private agent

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

`Agent()` starts a private engine when you enter the context. The engine has no HTTP listener.
On exit, the agent stops the engine. Exit does not undo file changes.

In a program with an event loop, use `AsyncAgent`:

```python
from blockether.vis import AsyncAgent


async def summarize():
    async with AsyncAgent(project=".") as agent:
        result = await agent.run("Summarize this project without changing files.")
        session = await agent.session
        print(session.id, result["status"])
```

### Get a validated result

Pass a Pydantic model as `response_model`. Vis checks the answer against the model before it returns it.
If the answer still fails after `max_corrections` retries, Vis raises `errors.StructuredOutputError`.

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

With `AsyncAgent`, use `await agent.run(request, response_model=Quote)` to get the same checked result.

### Give the agent your functions

Pass an `Extension` in `extensions` to make its tools available to the agent.
The Python function runs in your process and can use your Python objects.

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

With `AsyncAgent`, pass the same declaration to `AsyncAgent(extensions=[extension])`.
Use `await agent.run(...)` and `await agent.session` to get the result and session.

### Refuse a tool call from your application

Declare a before hook with `@ext.hook(when="before", op=...)` and pass the extension to `Agent`.
Return `hooks.block(reason)` to refuse. Read [Op hooks](extension-api.md#op-hooks) for the callback format.

### Handle invalid answers

Catch `errors.StructuredOutputError` when the agent returns an answer that still fails validation.
Inspect the validation error before you retry. A retry can cost more model tokens.

## Connect to a gateway and run a task

Set `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`, and `VIS_PROJECT_ROOT` in the process environment.
Use a project path on the gateway machine. Do not put the token in source code.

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

The client releases its connection on exit. It does not stop the gateway.

To run the same task from a coroutine, replace `Client` and `Agent` with `AsyncClient` and `AsyncAgent`:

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

Use `Client.local(name="release-review")` to start or reuse the local SDK gateway.
Call `client.shutdown()` only when no other program needs that gateway.
Use `Client.stdio(root=".")` when one script must own a private engine instead.
`Client.gateway`, `Client.local`, and `Client.stdio` accept a `timeout` in seconds. The default is 30.
The `name` of a local client identifies its state and other data that the gateway stores for the client.

`Client.gateway(url, name=...)` and `AsyncClient.gateway(url, name=...)` set the SDK owner name.
Operations such as `state.set` use this name when no extension owns the call.

## List sessions and follow events

Use `Session.list(limit=10)` in a connected client. The result has `sessions` and `next_cursor`.
Use `Session.get(id)` to work with a saved session.
Pass `session=` to a session operation or set the default with `client.bind(session=session)`.

```python
from blockether.vis import Client, Session, fs

with Client.local() as client:
    for session in Session.list(limit=10)["sessions"]:
        print(session.id)
    session = Session.create()
    with client.bind(session=session):
        print(fs.exists("TODO.md"))
```

Without a client, operations that need Vis raise `errors.NotBound`. A session operation with no session raises
`errors.NoSession`. Do not use an entity from one client with another client.

## Use the async SDK

Use `AsyncClient` with `blockether.vis.aio`. Await operations that do I/O and use `async for` to read streams.
`AsyncAgent` has the same role as `Agent`. Do not call the sync API under an async client.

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

## See also

- To find sessions, inspect turns, or follow events, read [Sessions API](sessions-api.md).
- To declare tools and callbacks, read [Extension API](extension-api.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
