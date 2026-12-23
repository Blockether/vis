# vis-agent

Python SDK for Vis agent sessions and extensions.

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
Extension workers require `async def` for tool handlers. This includes methods
on objects registered with `Extension.expose`. The worker rejects sync tools at bind.

- [Extension guide](https://vis.blockether.com/extending.html) — add tools to Vis.
- [Decision models](https://vis.blockether.com/decision-models.html) — run local D1 decisions with text,
  images or WAV audio through `client.routes.post_systemone`.
- [Documentation](https://vis.blockether.com) — browse all guides and reference pages.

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

A finished result has `stdout`, `stderr`, and their omitted-character counts.
`out` still holds the merged output. Use `shell.logs(stream="stderr")` to read
just stderr; `stream="stdout"` reads just stdout. A terminal merges both into
stdout, leaving stderr empty.
