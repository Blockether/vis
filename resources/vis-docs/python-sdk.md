# Python SDK basics

The Vis Python SDK lets you embed a private agent in your program or connect to a session on a
gateway.
Scripts and extensions use the same operation names and result types.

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

A script that connects to a gateway needs only the Python package. Model calls can cost money.
Before you run a task that calls a model, configure a [provider and model](configuration.md). Set the
[access policy](jail.md) before the agent reads files.

### The first start of a private agent

If no installed engine matches the SDK, the SDK downloads the matching release to `~/.vis/sdk`
and checks its release checksums. The downloaded engine uses about 420 MB of disk space. To disable the download, set
`VIS_NO_AUTO_INSTALL=1`. To download before the script runs, [install the engine from Python](configuration-api.md#install-the-engine-from-python).

The engine prepares Python extensions on first start. The `startup_timeout` defaults to 120 seconds.
If startup exceeds that timeout, the SDK raises `errors.VisTimeout`. Set a longer `startup_timeout`
on `Client.stdio()` if needed.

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

`Agent()` starts an engine without an HTTP listener when you enter the context. Exiting stops the
engine but does not undo file changes.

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

Pass a Pydantic model as `response_model` to validate the answer before Vis returns it. See
[Handle invalid answers](#handle-invalid-answers) if Vis runs out of retries.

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

With `AsyncAgent`, use `await agent.run(request, response_model=Quote)`.

### Give the agent your functions

Pass an `Extension` in `extensions` so the agent can call its tools. Each function runs in your
process and can use your Python objects.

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

On the extension that you pass to `Agent`, add `@ext.hook(when="before", op=...)`. Return
`hooks.block(reason)` to refuse the call. See [Op hooks](extension-api.md#op-hooks) for the
callback format.

### Handle invalid answers

If the answer still fails validation after `max_corrections` retries, Vis raises
`errors.StructuredOutputError`. Catch the error and inspect it before you retry. Another retry
can cost more model tokens.

## Connect to a gateway and run a task

Set `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`, and `VIS_PROJECT_ROOT` in the process environment.
Keep the token out of source code. Use a project path on the gateway machine.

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

`Client.local(name="release-review")` starts or reuses a local SDK gateway. The `name` identifies
state and other data the gateway stores for the client. Call `client.shutdown()` only when no
other program needs that gateway. For a private engine, use `Client.stdio(root=".")` instead.

`Client.gateway`, `Client.local`, and `Client.stdio` accept a `timeout` in seconds. The default is 30.
`Client.gateway(url, name=...)` and `AsyncClient.gateway(url, name=...)` set the SDK owner name.
Calls such as `state.set` use that name when no extension owns the call.

## List sessions and follow events

In a connected client, `Session.list(limit=10)` returns `sessions` and `next_cursor`. Open a saved
session with `Session.get(id)`. Pass `session=` for one operation or set the default with
`client.bind(session=session)`.

```python
from blockether.vis import Client, Session, fs

with Client.local() as client:
    for session in Session.list(limit=10)["sessions"]:
        print(session.id)
    session = Session.create()
    with client.bind(session=session):
        print(fs.exists("TODO.md"))
```

An operation that needs a client raises `errors.NotBound` without one. A session operation raises
`errors.NoSession` without a session. Use an entity only with its own client.

## Use the async SDK

Use `AsyncClient` with `blockether.vis.aio`, not the sync API. Await I/O operations and read
streams with `async for`. Use `AsyncAgent` where synchronous code uses `Agent`.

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
