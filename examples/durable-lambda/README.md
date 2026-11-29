# Software factory: Vis on AWS Lambda

This example runs Vis as a service on AWS Lambda. Amazon S3 is the database. A GitHub
repository on Amazon EFS is the project, and each session works in its own clone of it.
On top are durable workflows on the Vis SDK: a run is one Vis session, it continues
after a worker stops, and it can wait at a gate until a person approves or rejects.

The project is [MIDI Studio](https://github.com/Blockether/midi-studio), in which each
song is [music21](https://www.music21.org/) code. It is a repository of its own, with
its own deployment.

| You want to | Read |
| --- | --- |
| See the parts | [Architecture](#architecture) |
| Write a workflow with a gate | [Workflows](#workflows) |
| Start the stack | [Deploy](#deploy), [Run it on your computer](#run-it-on-your-computer) |
| Know the size, the cold start and the speed | [Performance](#performance) |
| Know each key, address, limit and variable | [docs/reference.md](docs/reference.md) |
| Know what a session can and cannot get | [docs/security.md](docs/security.md) |

## Architecture

```mermaid
flowchart LR
  browser([Browser]) -->|HTTPS| front
  github([GitHub<br>the project]) -->|webhook| front
  subgraph public [Functions outside the VPC]
    front[front<br>pages, relay, wake]
    llm[llm<br>provider key]
    repo[repo<br>deploy key]
  end
  subgraph private [Network without internet]
    worker[workers<br>Vis gateway, sessions, runs]
    sync[sync<br>releases]
    efs[(EFS<br>releases, work)]
  end
  s3[(S3<br>state, runs, files, work)]
  front -->|start| worker
  worker <--> s3
  front <--> s3
  worker -->|model calls| llm --> provider([Model provider])
  worker -->|bundle| repo <-->|SSH| github
  repo --> sync --> efs
  worker --> efs
```

One container image holds all the code, and the variable `VIS_ROLE` selects the
function. The entry point is the Python runtime that Vis embeds: the image has no AWS
Lambda base image.

| Function | Holds | Work |
| --- | --- | --- |
| `front` | the webhook secret | Serves the pages and Vis web. Sends each call to the worker of its session as an object in S3, and streams the answer from S3. Joins the sessions of all the workers into one list and one search. |
| `worker` | no secret, no internet | Runs a Vis gateway and the workflow runs: one worker for each session, with its forks and its subagents. Saves its Vis home directory and the work of each session to S3. |
| `llm` | the provider key | Adds the key to a model call of the gateway. It is the only way from the worker to the provider. |
| `repo` | the GitHub deploy key | Copies `main` to S3 and pushes the commits of a session. It never uses force. It keeps the workflows of S3 the same as the files `workflows/*.py` of `main`. |
| `sync` | no secret | Puts a snapshot of `main` on EFS as the current release. |

- **One worker for each session.** A worker takes its lease in S3 with a conditional
  write and saves checkpoints of its Vis home directory. Before the Lambda time limit,
  it gives its work to a new worker. Without work, it stops: nothing runs when nobody
  uses the stack. A session does not wait for another session, and only the Lambda
  quota of the account limits the number of workers. The worker `main` owns the
  machine: its settings, the project and the groups. Each other worker copies them, so
  a setting of the machine, of the project or of a group applies to each session. Vis
  web shows all the sessions in one list and searches their titles, requests, replies
  and thinking. An open tab of Vis web that nobody uses keeps no worker: `front`
  answers its reads, and the reads of a session that a person opens, from the record
  of the last worker.
- **A commit on `main` becomes a release.** A new session and a new run get a clone of
  the newest release. `durable.resync()` puts the work of a session on a newer release.
- **A session publishes with `durable.publish(message)`.** The push goes to `main` when
  `main` did not move, else to a branch `durable/<id>`.

## Workflows

A workflow is one Python file. The function with `@workflow` is its entry, and each
step is a function with `@activity`. The transcript of the session is the record of a
run: each request of an activity is one turn, and a decision at a gate is one turn too.
A new process starts the function again, and a request that the transcript has returns
the answer of its turn at once. Thus decide only from the input and from the answers of
the session. The Python code of an activity runs again in each new process.

No work runs again by itself. A person can retry a failed run with the button Retry in
a fork, and a workflow can retry an activity with `@activity(retries=2)`. A retry forks
the session: the fork has the transcript before the failed activity, and the run
continues in the fork. The session of the failed attempt stays as it is. The files of
the work directory do not go back.

```python
from pydantic import BaseModel

from durable.workflows import activity, workflow


class Work(BaseModel):
    song: str
    tests_passed: bool


@activity(title="Write the song sheet")
def specify(ctx, prompt: str):
    return ctx.document("SONG.md", f"Write the song sheet for: {prompt}")


@activity(title="Approve the song sheet")
def approve(ctx, sheet):
    return ctx.gate("sheet", "Approve the song sheet", document=sheet)


@activity(title="Record the song")
def record(ctx) -> Work:
    return ctx.ask("Record the song of SONG.md as code and run the tests.", Work)


@workflow(title="Song factory")
def song_factory(ctx, prompt: str = "A slow song about a night train"):
    sheet = specify(ctx, prompt)
    if approve(ctx, sheet).approved:
        return record(ctx)
```

| Call | Result |
| --- | --- |
| `@workflow(title=, description=, model=)` | The entry of the file. Its parameters are the inputs of a run |
| `@workflow(activities=[...], requests=[...])` | The middleware of the run: functions around each activity and around each request |
| `@activity(title=, retries=0)` | A step of a run. With `retries`, a failed step runs again in a fork of the session |
| `ctx.ask(request, Model)` | A validated Pydantic object from the session |
| `ctx.ask(request)` | The answer as text |
| `ctx.ask(request, llm="qwen3.8-max")` | The answer of another language model, for this request only. `ctx.document` and `ctx.delegate` take `llm=` too |
| `ctx.delegate(tasks)` | The session gives each task to its own subagent. Returns the answer of each subagent, in the order of the tasks |
| `ctx.document(name, request)` | The session writes a file and attaches it. Returns a `Document` |
| `ctx.gate(key, title, about="", document=None)` | Stops the run until a person decides. Sends the decision to the session as one turn. Returns a `Decision` with `approved` and `comment` |
| `ctx.note(text)` | A line in the record of the run |

### Models and subagents

A run uses the model of its session: `@workflow(model=)` selects it. `llm=` selects
another model of the stack for one request, and the next request uses the model of the
session again. A request on another model does not use the prompt cache.

```python
@activity(title="Review the song")
def review(ctx) -> list[str]:
    plan = ctx.ask("Name the two weakest parts of the song.", llm="qwen3.8-max")
    return ctx.delegate(
        [
            {"task": f"Check the chords. {plan}", "role": "research", "title": "Chords"},
            {"task": f"Check the drums. {plan}", "role": "research", "model": "gpt-oss-120b"},
        ]
    )
```

A task of `ctx.delegate` is a text, or a `Task`: a typed dict with `task` and optional
`title`, `role` (`research`, `implement` or `verify`), `model`, `provider`,
`iteration_budget` and `files`. A type checker refuses another field or another role.
A subagent has the context of the session and works in the same directory.
The session starts the subagents in one turn, with a Python block that `ctx.delegate`
gives. The answers come from the tool output of that turn, not from the text of the
session. Thus the transcript has the delegation: a new process of the run and a fork
start no second subagent. The session answers a subagent that asks a question. A
subagent that does not complete fails the activity.

### Middleware

A workflow can have middleware, as a Ring handler has. A middleware is a function
around a call: it gets the context, the call as a value and the next function. An
activity still returns its typed result, and the workflow function stays plain Python.

```python
from collections.abc import Callable
from dataclasses import replace
from typing import TypeVar

from durable.workflows import Context, Reply, Request, Send, Step, activity, workflow

T = TypeVar("T")


def audited(ctx: Context, step: Step, call: Callable[[], T]) -> T:
    result = call()
    ctx.note(f"{step.title} gave a {type(result).__name__}")
    return result


def cheap(ctx: Context, request: Request, send: Send) -> Reply:
    if ctx.step and ctx.step.name == "specify":
        return send(replace(request, llm="qwen3.8-max"))
    return send(request)


@workflow(title="Song factory", activities=[audited], requests=[cheap])
def song_factory(ctx, prompt: str = "A slow song about a night train"): ...
```

| Middleware | Gets | The next function |
| --- | --- | --- |
| `activities=[...]` | Each activity as a `Step`: `seq`, `name`, `title`, `arguments` and `named` | `call()` runs the activity and returns its result |
| `requests=[...]` | Each request of an activity as a `Request`: `text`, `llm`, `provider` and `timeout` | `send(request)` returns a `Reply`: the `text` of the answer and the `turn_id` |

- The types are real for a type checker: an activity has the arguments and the result type of its function, and `ctx.ask(request, Model)` gives a `Model`. No type of the SDK is `Any`.
- `arguments` and `named` of a `Step` hold `object` values, because one middleware gets each activity. Use `isinstance` before you use a value.
- The first middleware of a list is the outer one.
- `ctx.step` is the activity that runs.
- A middleware of `activities` returns the result type of the activity: `call: Callable[[], T]` and `-> T`. It can return another result of that type, or a result for an activity that failed. A type checker cannot know the type of a result that the middleware makes itself, so give it with `typing.cast`. With `retries`, each attempt goes through the middleware.
- A middleware of `requests` can change the request with `dataclasses.replace`, and it can send more than one request. The decision of a gate does not go through it.
- A middleware runs again in each new process of the run, as the code of an activity does. The transcript knows a request by the text that the last middleware sends. Thus a middleware that changes the text must give the same text each time.

### A gate

A gate is the one way in which a run waits for a person. The run has no process while
it waits, and its worker stops when it has no other work.

```mermaid
sequenceDiagram
  participant P as Person
  participant A as API
  participant S as S3
  participant R as Run process
  participant V as Vis session
  R->>A: event waiting with the gate key
  A->>S: the run has the status waiting
  Note over R: the process ends
  P->>A: POST runs/ID/gates/KEY, approved and comment
  A->>S: the decision in the run
  A->>R: a new process starts
  R->>V: read the transcript
  Note over R: each request of the transcript returns at once
  R->>V: the decision as one turn
  Note over R: ctx.gate returns the Decision
```

A later process of the run reads the decision in the transcript. A fork that ends
before the gate does not have the decision turn, so the run sends the decision again.

A decision is for the document that the person read: the gate keeps its name, its
version and its size with the decision. When the run has another version of the
document in its new process, the decision does not apply. The run writes a note and
waits again with the new version. This occurs when an activity that made the document
runs again, for example after a change of the run record between two deployments.

A person decides in one of four places: the Workflows page, the Factory page, the
Gates tab of the Workflows app in Vis web, or the API. A decision is approve or
reject, with an optional comment. One key holds one decision. For a second decision, use a new
key: `sheet_1`, then `sheet_2`.

### The three workflows

| Workflow | Input | Work |
| --- | --- | --- |
| [`song_factory`](workflows/song_factory.py) | `prompt` | From a prompt to a song on GitHub, with two gates |
| [`studio_review`](workflows/studio_review.py) | none | Runs the tests and the lint, reads each song and writes `REVIEW.md`. High findings also get a fix plan |
| [`remix_and_publish`](workflows/remix_and_publish.py) | `request` | Changes one song. When the tests pass, pushes it to GitHub. Else writes a failure report |

```mermaid
flowchart LR
  prompt([Prompt]) --> specify[specify<br>SONG.md]
  specify --> sheet{Gate<br>the song sheet}
  sheet -->|reject with a comment| rework[rework<br>SONG.md] --> sheet
  sheet -->|approve| record[record<br>code and tests]
  record --> song{Gate<br>the song}
  song -->|reject with a comment| record
  song -->|approve| ship[ship<br>durable.publish] --> main([GitHub main])
```

The session records the song in its own clone and does not publish it. At the second
gate, the Review app of the session shows each change. Only an approval starts the
push. After 3 rejections at one gate, the run ends without a push.

## The pages

| Page | Content |
| --- | --- |
| `/dashboard` | The workflow editor and the runs. Save commits the file `workflows/<name>.py` to `main` of the repository, and a change of that file in GitHub comes to the editor. A waiting run shows its gate. `/` goes here |
| `/dashboard/factory` | The song factory as a line of stations: give a prompt, decide at each gate, see the commit |
| `/dashboard/vis` | Vis web with the sessions. The global apps button of its header opens the Workflows app: Run, Gates and History |

The stack has no sign-in: each person who has the address can use each page.

Vis web can take dictation. The image holds the speech-to-text model NVIDIA Parakeet
TDT 0.6B v3 (CC BY 4.0), and the worker loads it at the first recording.

## Deploy

You need the AWS CLI version 2, the GitHub CLI with admin rights for the repository,
`git`, `ssh-keygen`, `jq`, `openssl`, and Docker or Podman.

```sh
REPOSITORY=<owner>/midi-studio \
DURABLE_LLM_URL=https://<provider>/v1 DURABLE_LLM_KEY=... \
DURABLE_MODELS='[{"name":"<model>","context":<tokens>,"output_limit":<tokens>}]' \
./deploy.sh
```

The script is safe to run again and prints the address of the stack. Vis web and the
Vis apps show the stack with its machine name: `DURABLE_MACHINE_NAME`, else
`Software factory`. [Cost](#cost) gives the cost of the stack. The
image gives its workflows only to a stack that has none: a stack with workflows keeps
its own files.

## Performance

Measured on 2026-11-15 and 2026-11-16 in `eu-central-1` on arm64, with a small number
of samples. The times of a call are from one computer in Europe.

| Measure | Value |
| --- | --- |
| Image in ECR | 1.58 GB compressed, 3.64 GB on disk. The speech model is 0.49 GB of the compressed size |
| Cold start of a function (`Init Duration`) | `front` 0.3 to 0.4 s, `worker` 0.6 to 1.2 s, `llm` 0.4 to 0.6 s, `repo` 0.4 s, `sync` 0.7 s. The first start after a new image: 1.4 s |
| Worker start, from the invocation to a ready gateway | 1.4 to 4.2 s: state from S3 0.1 to 0.2 s, project 0.1 s, Vis gateway 1.2 to 4.0 s |
| First answer when no worker runs | 2.7 to 3.3 s for `GET /dashboard/api/status` through `front`, S3 and `worker` |
| New session | 5.8 to 7.8 s: a new worker makes a new Vis home directory |
| Answer when a worker runs | 0.3 s for the same call and for `GET /healthz` |
| Read of an open tab of Vis web when no worker runs | 0.2 s from the record of the last worker. No worker starts |
| A person opens a session whose worker stopped | 0.2 s for each read, from the record. No worker starts |
| Four runs that start at the same time | Each run has its own worker, as each session has. The first step of each run starts 7 to 8 s after the start |
| First answer from the session of a run whose worker stopped | 3.2 s, then 0.4 s |
| Decision at a gate when the worker of the run stopped | The answer comes in 1.9 s. The run continues from its checkpoint in S3 |
| Session list of Vis web | 0.3 s. `front` makes the list from S3 and starts no worker |
| Page `/dashboard` | 0.2 to 0.3 s. `front` serves a page without the worker |
| Memory in use | `front` 86 MB, `llm` 81 MB, `repo` 104 MB, `sync` 69 MB. `worker` 634 MB with an idle gateway, 2953 MB with the speech model and two runs. The worker of one run: 604 MB for a read, 850 to 1190 MB for the run |
| Dictation of 6.4 s of speech | 7.5 s for the first recording, which loads the model, then 0.6 s |
| Run of `song_factory` | 14 to 24 minutes: 1 to 3 minutes to the song sheet, 11 to 20 minutes to record the song. A script decided each gate at once |
| Run of `remix_and_publish` | 8 minutes |
| A change of a workflow in GitHub, from the commit to the stack | 7 to 9 s: GitHub calls the webhook after 2 to 3 s, then `repo` reads `main` in 5 to 6 s. Without the webhook, 15 minutes at most |
| Save or Delete in the editor, from the press to the message | 8 to 10 s: the commit is on GitHub after 3 to 4 s, then `repo` reads `main` again |
| Save that the repository refuses, because `main` has another version | 3 s |

A worker stops after 60 s without work, so the next call that needs the worker pays
the first answer time again. A run continues when its worker changes.

## Cost

List prices of `eu-central-1` on 2026-11-16, without tax and without a free tier. The
model cost is the cost that Vis counts for `qwen3.8-max`: 5 USD for a million input
tokens and 15 USD for a million output tokens. Your provider sets the real price.

| Part | Cost |
| --- | --- |
| Stack without work | About 9 USD each month: 8.76 USD for the interface endpoint of Lambda, 0.2 to 0.9 USD for the five images in ECR and 0.1 USD for the two schedules. EFS, S3 and the logs cost less than 0.02 USD |
| Worker | 0.19 USD for each hour that a worker lives. Each session has its own worker. A call to a session without a worker costs 0.004 USD, for the 60 s that the worker stays. An open tab of Vis web that nobody uses starts no worker, and a person who reads a session starts none |
| Run of `song_factory` | AWS 0.06 to 0.09 USD. Model 2 to 5 USD: 0.3 to 0.9 million input tokens and 17,000 to 31,000 output tokens |
| Run of `remix_and_publish` | AWS 0.04 USD. Model 3 USD: 0.5 million input tokens and 19,000 output tokens |
| Run of `studio_review` | AWS 0.08 USD. Model 2 USD: 0.3 million input tokens and 24,000 output tokens |

The eight runs of the measurement used 3.1 million input tokens and 144,000 output
tokens: 17.64 USD. The free tier of Lambda, 400,000 GB-seconds each month, pays for
27 hours of one worker.

## Run it on your computer

`python -m durable.local` runs all five functions on one computer, each worker in its own process, with directories in
place of S3, EFS and GitHub. Use it only for development: nothing isolates the key there.

```sh
docker build --platform linux/arm64 -t durable-lambda .
docker run --rm -p 8080:8080 --entrypoint /opt/vis/vis-agent-python/python/bin/python3 \
  -e DURABLE_LLM_URL=https://<provider>/v1 -e DURABLE_LLM_KEY=... \
  -e VIS_MODELS='[{"name":"<model>","context":<tokens>,"output_limit":<tokens>}]' \
  durable-lambda -m durable.local
```

Then open http://localhost:8080.

## Security

- Only `llm` can read the provider key and only `repo` has the deploy key. The worker
  network has no route to the internet.
- The stack has no sign-in. Give the address only to people that you trust.
- The Vis jail cannot start in Lambda. The code of a session runs as the user of the
  worker and can read the data of the other sessions: one stack is for one team.
- A gate is a step of a workflow. It is not a security control.

[docs/security.md](docs/security.md) has each threat and its control.

## Files

| Path | Content |
| --- | --- |
| [`durable/`](durable) | The five functions. [`settings.py`](durable/settings.py) is the one module that reads the environment |
| [`durable/workflows/`](durable/workflows) | The workflow SDK, the runs and the process of one run |
| [`workflows/`](workflows) | The three workflows |
| [`extension/`](extension) | The Vis extension with the alias `durable` |
| [`web/`](web) | The pages |
| [`Dockerfile`](Dockerfile), [`requirements/`](requirements), [`extensions.yml`](extensions.yml), [`vendor.sh`](vendor.sh) | The image, with a hash for each download |
| [`template.yaml`](template.yaml), [`deploy.sh`](deploy.sh) | The stack and its deployment |
| [`docs/`](docs) | The reference and the security page |
