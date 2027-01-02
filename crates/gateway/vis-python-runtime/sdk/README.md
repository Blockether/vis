# vis-agent

Python SDK for Vis agent sessions and plugins.

```sh
pip install vis-agent
```

You need Python 3.12+ on Linux or macOS and a configured model provider. You do not
have to install Vis first. A local run uses the installed `vis-agent` only when it is
the same release as the SDK. Otherwise the SDK downloads only that release's engine into
`~/.vis/sdk` and checks it against the release checksums. Set `VIS_NO_AUTO_INSTALL=1` to
turn this off. To download the engine ahead of time, for example in a container image, run
`python -c "from blockether.vis import machine; print(machine.install())"`.

## Gateway protocol 26

`Session.model()`, `keybindings.list()`, `hitl.pending()` and `View.list()` read
included session data. Settings reads use the batched settings endpoint.

For raw routes, use `get_session(..., query={"include": "model,live_views"})`,
`get_session_turn_steps(...)` for the steps of a turn and
`get_automations(query={"id": automation_id})` in place of the old dedicated reads.
Live-view includes accept `summary`, `placement` and `archived` filters. Job
follow-ups use the machine-wide job ID, even if the job was submitted in a session.
Do not pass `session=` to `speech.events()` or `speech.transcription_events()`.

## Run a local agent

```python
from blockether.vis import Agent

with Agent(project=".") as agent:
    result = agent.run("Summarize this project without changing files.")
    print(result["status"])
```

The SDK starts or reuses a shared local Vis gateway (`Client.local()`) and stops it when
the last program closes. Tasks can incur provider charges and can change project files.
See [run a local agent](https://vis.blockether.com/python-sdk.html#run-a-local-agent).
The first run with a new engine copy can take more than one minute. See
[the first start of a local agent](https://vis.blockether.com/python-sdk.html#the-first-start-of-a-local-agent).

- [Python SDK guide](https://vis.blockether.com/python-sdk.html) — run a local
  agent, continue a conversation or connect to a shared gateway.
- [Python API reference](https://vis.blockether.com/python-sdk-api/) — browse
  classes, methods, signatures and types generated from the SDK source.
Plugin workers require `async def` for tool handlers. This includes methods
on objects registered with `Plugin.expose`. The worker rejects sync tools at bind.

- [Plugin guide](https://vis.blockether.com/extending.html) — add tools to Vis.
- [Decision models](https://vis.blockether.com/decision-models.html) — run local D1 decisions with text,
  images or WAV audio through `client.routes.post_systemone`.
- [Documentation](https://vis.blockether.com) — browse all guides and reference pages.

## Read projects as an operator

This is separate from `Client.local()`. It never starts a gateway. Unlock
LOCAL and put its trusted `vis` executable on an absolute `PATH` entry.
In a trusted operator terminal, run `vis sdk grant projects-read` for LOCAL
or `vis --gateway office sdk grant projects-read` for a paired REMOTE alias.
Confirm the scope. It applies to trusted scripts on this host, not just one
Python process. Keep model workers isolated from the CLI and its agent.

```python
from blockether.vis import Client

with Client.remote("office") as client:  # Client.operator() for LOCAL
    projects = client.routes.get_projects()
```

Only project listing is authorized. For asyncio use `async with await
AsyncClient.remote("office")` or `async with await AsyncClient.operator()`.
Use `sdk revoke projects-read` with the same gateway selection to end SDK
access without ending CLI access. Restarting LOCAL clears grants.

## Shell input and output

With a client bound to a session, keep a pipe open with `is_stdin_open=True`.
`type()` adds a newline by default. Use `is_enter=False` for raw text and
`is_last=True` to close the pipe and send EOF.

```python
from blockether.vis import Shell

shell = Shell("cat", stdin="hello ", is_stdin_open=True)
shell.type("world", is_last=True)
result = shell.wait()
print(result.stdout)  # hello world
```

`stdout` and `stderr` are the whole text of each stream, on the result and on the
shell itself while it runs. They are never mixed. A terminal has one stream, so all
its text is in `stdout`.
