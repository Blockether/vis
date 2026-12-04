# Reference

The details of [Software factory](../README.md): the data, the addresses, the limits and the variables.

## The custom runtime

The image starts from Amazon Linux 2023. It has no AWS Lambda base image and no runtime
interface client. Its entry point is the Python interpreter of the Vis version in the
image:

```dockerfile
ENTRYPOINT ["/opt/vis/vis-agent-python/python/bin/python3", "-m", "durable"]
```

[`durable/lambda_runtime.py`](../durable/lambda_runtime.py) speaks the Lambda Runtime API with
the standard library. It supports plain answers and streamed answers.

## S3 is the database

| Key | Content | Kept for |
| --- | --- | --- |
| `lease.json` | The active worker of the shard `main`, its last checkpoint and the work that waits | permanent |
| `shards/<shard>/lease.json` | The same for another shard | until the last session of the shard is deleted |
| `machine` | The machine of `main`: its settings, the project and the groups with their settings and MCP servers. Each other worker copies it | permanent |
| `routes/<id>` | The shard of a session or of a run. An id without this object is in `main` | permanent for a run; for a session, until a person deletes it |
| `pending/<shard>` | A shard that can have work. The schedule starts its worker again | until the work ends |
| `blank/<shard>` | A shard where no session has a turn | until the first turn, or 1 day without a call |
| `calls/<shard>/<id>` | A call for the worker of a shard | 1 day |
| `bells/<shard>` | The id of the last call of a shard | until the last session of the shard is deleted |
| `lists/<shard>` | The list rows of the sessions of a shard, for the session list of Vis web | the same |
| `texts/<shard>` | The requests, the replies and the thinking of the sessions of a shard, for the search of Vis web | the same |
| `seen/<shard>/record` | The names of the reads that the last worker of a shard recorded. Without names while a worker runs | the same |
| `seen/<shard>/<version>/<hash>` | The answer to one recorded read | until the next record |
| `state/<worker>/<n>.tar.gz` | A checkpoint of the Vis home directory of a shard: sessions, transcripts, attached files, settings | the last one of each shard; a checkpoint of a failed worker stays |
| `workflows/<name>.py` | The source of a workflow: a copy of the file `workflows/<name>.py` on `main` of the repository. Only `repo` writes it | permanent |
| `runs/index.json` | One line for each of the 300 newest runs | permanent |
| `runs/<run>/run.json` | What the pages show of a run: its workflow activities, the decisions at its gates (`approved`, `comment` and the time) and the sessions that it left with a fork. The record of the work is the transcript of the session | permanent |
| `runs/<run>/workflow.py` | The source that the run uses, also after an edit of the workflow | permanent |
| `attached/<session>/<name>` | A copy of the newest version of each file that a session attached | permanent |
| `tmp/<session>/<path>` | The files that a session wrote in `/tmp` and in its work directory | 7 days |
| `work/<name>/meta.json` | The newest copy of a work directory: its commits, its time and its session | until a person deletes the session |
| `work/<name>/<commit>.bundle` | The Git work of that copy: the commits after the release, and one commit with each file that is not committed | until the next copy |
| `relay/<call>/…` | The parts of one answer on the way to the browser | 1 day |
| `outbox/<id>.bundle` | The commits that a session publishes | 1 day |
| `repo/HEAD` | The commit of `main` at the last fetch | permanent |
| `repo/snapshots/<commit>.tar.gz` | One snapshot for each commit of `main` that the stack fetched | 30 days |

The bucket also keeps each old version of an object for 7 days.

A worker takes the lease of its shard with a conditional write. It saves a checkpoint
when the home directory changed and names the checkpoint in the lease with a second
conditional write. Then it deletes the earlier checkpoint. A worker that lost the lease
cannot replace newer state. All sessions of a shard are in its one home directory, so
a shard holds many sessions and each new worker of the shard gets them all.

A worker that stops between the upload of a checkpoint and the lease write leaves that
checkpoint in `state/`. The template has no lifecycle rule for `state/`: a rule can
remove the only checkpoint of a stack that nobody used for some days. The lease names
the checkpoint that counts. You can delete each other object in `state/`.

## Each session has its own worker

A shard is one Vis home directory with its own worker, lease and checkpoint. Each
session that a person starts gets a new shard, and each workflow run that makes its
own session gets one. The forks and the subagents of a session stay in its shard, and
a run in an existing session stays in the shard of that session. Thus a session does
not wait for another session. The shard `main` owns the machine: its settings, the
project, the groups, the automations and the devices. It also has the sessions that
an earlier version of the stack made.

- `front` reads `routes/<id>` for the session or the run of a call and sends the call to the worker of that shard, as an object in `calls/`. A call that makes a session goes to a new shard. A repeated call with the same `idempotency_key` goes to the same shard.
- Only `main` changes the machine. After each change, it writes the settings of the machine, the project and the groups, with the settings, the MCP servers and the MCP server switches of each group, to the object `machine`. Each other worker copies this object before it answers a call, so a setting of the machine or of a group applies to each session. The settings of a project are a file in the project directory on EFS, which all the workers read. A group has another id in each home directory: the worker changes the ids at its border, so each client sees the ids of `main`.
- A call for the settings or the MCP servers of a session, or for a reload of its extensions, goes to the worker of that session. `main` answers for the machine, a project and a group.
- `front` makes each page of the session list and of a search from the rows of `lists/` and the rows of `main`, so the list starts no worker. It counts the sessions of each group, and it shows the sessions of an archived group as archived. For a list call that names a page of the groups, `main` gives the groups of the page and `front` gives the sessions of those groups. The rows are in the order of the gateway, and the cursor of a page names the place in `main` and in the other shards.
- A search finds a session by its title, and by each request, each reply and the thinking of each turn. Each worker records these texts in `texts/`, and `front` searches them with the rules of the gateway.
- The archive of all the sessions of a project or of a search, and the delete of a group with its sessions, go to each shard that has one of the sessions, 16 shards at a time, and then to `main`. `front` joins the answers.
- `front` joins the event streams of the shards whose sessions a browser follows, and the fleet feed of each shard that has a worker. An event stream does not start and does not keep a worker: `front` holds the stream while a shard has no worker, and joins the worker when a call starts one. When a worker stops, the stream ends and Vis web connects again.
- Vis web reads the list, the session that a tab shows, its settings and the parts of the machine again each 30 s and when its event stream starts again. Such a read does not keep a worker. A worker that stops records its answers to these reads in `seen/`, together with the reads that Vis web makes when a person opens a session: the transcript, the views, the model and the settings. `front` answers from the record while the shard has no worker. Thus an open tab that nobody uses keeps no worker and starts none, and a person can read a session without a worker.
- A worker stops after 60 s without work. A call to its session, a decision at a gate or the schedule starts a new worker from the checkpoint.
- A worker that fails saves its home directory, releases its lease and starts the next worker at once, two times at most. When the platform stops a worker, its lease ends after 30 s, and the next call or the schedule starts a new worker.
- When the last session of a shard is deleted, its worker deletes the lease, the checkpoint, the list, the texts and the record of the shard.
- A session without a turn is in no list. When its shard gets no call for 1 day, the schedule starts its worker one time, and the worker deletes the shard. A turn or another call in that day keeps the session. A run that waits at a gate keeps its shard.

The limits:

- All workers use the one `worker` function with 4096 MB. The function has no reserved concurrency: the Lambda quota of the account is the largest number of workers at the same time. `front` has 50 instances, and each call and each open event stream uses one.
- Council and the read of another session work only in one shard: a session, its forks and its subagents. A session cannot send a message to the session of another shard.
- The first time that a person opens a session with a new answer, Vis web marks the answer as seen. This is a write: the worker of that session runs for about 60 s. A read that no tab made before, for example an older page of a long transcript, also starts the worker one time.
- A change of the status of a session is in the fleet feed only after `front` joined the worker, 10 s at most after its start. The list read of Vis web, each 30 s, shows the status then.
- When the platform stops a worker, the work after its last checkpoint is lost: 15 s at most. Without a call, the schedule starts the new worker in about 90 s.
- A session that a client makes with a `workspace_id` is in `main`. `main` puts the groups in pages by the time of its own sessions.
- `front` holds the search texts of all the shards in memory. Its 512 MB are the limit of the search.

## A commit becomes the project of the next worker

1. GitHub calls the webhook `/hooks/github`. The `front` function checks the signature and starts `repo`. A schedule also starts `repo` each 15 minutes.
2. `repo` clones `main` with the deploy key and writes `repo/snapshots/<commit>.tar.gz`.
3. `sync` extracts the snapshot into a hidden directory and renames it to `releases/<commit>`.
4. `sync` writes a new `CURRENT` file and renames it over the old one.

## A workflow has two places

The file `workflows/<name>.py` on `main` is the workflow. S3 has a copy, which a run
reads. `repo` is the only writer of both places:

- Save and Delete in the editor are a commit of `repo` on `main`.
- In step 2 above, `repo` also makes the workflows of S3 the same as the files of
  `main`. Thus an edit, a new file and a removal in GitHub come to the stack with the
  webhook, or 15 minutes later at most.
- Save sends the source that the editor opened. When `main` has another source, `repo`
  commits nothing and the editor says so. Open the workflow again to get the new source.
- `repo` copies only a regular file with a workflow name that is not larger than a
  workflow. It ignores a link, another name and a subdirectory.
- The first fetch of a stack commits the workflows that only the stack has: the sample
  workflows of the image for a new stack, or the workflows of S3 that `main` does not
  have for a stack from before this rule.

Steps 3 and 4 each end with one rename. A reader sees the old release or the new
release, and never a part of one. `work/main` is the directory of the one Vis project.
A worker reads `CURRENT` at its start and brings the commits of that release into
`work/main`: as a fast-forward, else as a merge. If Git cannot merge, the directory
stays as it is and the next worker tries again. Each new session and each new workflow
run reads `CURRENT` again and gets a clone of the newest release. `sync` keeps the 5
newest releases.

## Each session has its own work directory

Many persons can work at the same time. Each session that a person starts gets its own
clone of the newest release, in `work/<id>` on EFS. Each workflow run that makes its
own session gets `work/<commit>-<run>`. The work of one session does not change the
files of another session.

| Event | Result |
| --- | --- |
| A session starts | The worker makes a clone of the newest release and gives it to the session as its directory. |
| A step of a session ends | The extension tells the worker. In at most 15 seconds, the worker copies the Git work of the directory to `work/<name>/` in S3. A worker also copies the work when it stops. |
| The directory is gone | The next turn or run of the session makes it again from the copy in S3. The worker removes a directory that nothing changed for 14 days, and a new file system has no directory. |
| `main` moved | The session keeps its release. `GET /dashboard/api/sessions/<id>/workspace` shows that the directory is behind. `POST /dashboard/api/sessions/<id>/resync` puts the work on the newest release. |
| A person deletes the session | The worker removes the directory and the copy in S3. |

The copy is a Git bundle. It holds each branch of the directory and one commit with
each file that is not committed, also a new file. Git does not put an ignored file in
it. S3 holds only the newest copy. The copy of the work of a workflow run is the same:
it stays until a person deletes the session of the run.

A resync is a Git rebase: the commits of the session go on the newest release, and the
files that are not committed go on them again. When Git finds a conflict, the directory
stays as it was and the answer names the files. Then change those files in the session
and try again, or publish the work to a branch. A resync does not start while a turn or
a run works in the session. The model can do it in its own turn with `durable.resync()`.

A delete of a session group or of a project with its sessions removes the work of each
deleted session. A fork of a session works in the directory of its source session, so
the directory stays until the last of those sessions is deleted.

## A session publishes to GitHub

The worker has no route to GitHub and no key. The tool `durable.publish(message)`
commits the work, makes a Git bundle of the new commits and puts it in `outbox/`. The
`repo` function verifies the bundle and pushes it. When `main` did not move, the push
goes to `main`. Else it goes to a branch `durable/<id>`. The function never uses
force. A publication that repeats, with no new commit, pushes nothing and makes no
branch: the answer names the branch that has the commits and has `pushed` false. The
deploy key opens only this one repository.

Thus a session can change `main`. A release is a copy of `main`. No person reviews it
first. GitHub runs the files of `.github` with internet access, so `repo` refuses a
push that changes this directory, and `deploy.sh` turns off GitHub Actions for the
repository.

## Temporary work goes to S3

The extension has a hook after each `py3` block, so the copy of a step is a best effort at the end
of that step. It finds the files that changed in `/tmp` and in the work directory and sends
them to `tmp/<session>/tmp/` and `tmp/<session>/project/`. The hook records the files of a step
before it sends them, so it does not send an unchanged file again when a send fails. A process
that the block starts can write after the copy, and that file waits for the next block. The Files
tab of a session shows them below the attached files. S3 removes them after 7 days. The hook copies only regular files. It does
not follow a link. The copy that brings a work directory
back is in `work/`: see [Each session has its own work directory](#each-session-has-its-own-work-directory).

A new worker starts with another `/tmp`. Before the first step of a session on a worker,
the hook writes the `/tmp` files of the session from their copies. A file stays when the
worker has it and the copy is not newer. Thus a file in `/tmp` comes back while S3 has
its copy: 7 days after its last change, and only a file of at most 1 000 000 bytes. The functions and
the variables that a session defines in its sandbox are in the Vis home directory, so
the checkpoint keeps them without a limit of time.

## A document is a Vis attachment

A document of a session is a native Vis attachment. The extension adds no tool for it.
The model calls the verbs that each Vis session has:

```python
attach(content.encode(), "SPEC.md")  # save a document; the same name again is the next version
list_attachments()  # the files of the session
read_attachment("SPEC.md")  # the bytes of the newest version
```

Vis keeps each version of an attached file in the session, so the transcript shows the
file and a checkpoint holds it. The pages read documents from S3. Thus the API copies
each new attached file to `attached/<session>/<name>` when a page or a workflow lists
the attached files of a session (`Files.mirror` in [`durable/vis/files.py`](../durable/vis/files.py)).
The S3 object has the metadata `version` and `turn`, and the list gives the two values
for each file. S3 holds only the newest version of a name.

## The review of a session

The image has the Vis extension [`vis-review`](../../../packages/vis-review). It records
each step of a session that changes files. After the first such step, the button
"Session apps" in the header of Vis web shows the app "Review": the changed files as a
diff, with an undo for a file, for a step and for the session. The command `/review` is
not necessary. The record of the review is in the Vis home directory, so each
checkpoint has it and a new worker shows the same review.

## One project and two groups

Vis web shows one project, with the name of the repository. Its directory is
`work/main`, so the project stays when the repository changes. The project has two
session groups:

| Session | Place in Vis web |
| --- | --- |
| A session that a person starts | The group Sessions of the project |
| The session of a workflow run | The group Workflows of the project |

Each session works in its own directory and is only listed in its group. A session
that a person starts in another group stays in that group. Each worker makes the project
and the groups at its start, and `front` shows the sessions of all the workers in the
one project. To change the name of
the project, use "Rename project" in the project menu of Vis web. The worker does not
replace a changed name.

## Addresses

The address of the stack is the Function URL of `front`: the output `Url` of the stack.
The stack has no sign-in: each person who has the address can use each page and each
call. Only the webhook checks its caller.

| Address | Result |
| --- | --- |
| `POST /hooks/github` | Starts a fetch of `main`. Needs the signature of GitHub |
| `GET /dashboard/assets/*`, `GET /dashboard/vendor/*` | The scripts, the styles, the editor and the fonts of the pages |
| `GET /<file>` | The static files of Vis web |
| `GET /dashboard`, `/dashboard/factory` | The pages of the dashboard |
| `GET /dashboard/vis` | Vis web |
| `GET /` | Goes to `/dashboard` |
| `/v1/*` | The Vis gateway: sessions, turns, events, attached files |
| `/dashboard/api/*` | The Software factory API of the worker |

The Software factory API has these addresses below `/dashboard/api/`. A body and an answer are JSON.

| Method and address | Body | Result |
| --- | --- | --- |
| `GET status` | | The release, the project directory, the repository, the models, the start time of the worker and the number of runs that are queued or running |
| `GET workflows` | | The workflows with their inputs and workflow activities |
| `POST workflows/check` | `{source}` | The description of a source that is not saved, or the syntax error |
| `GET workflows/<name>` | | One workflow with its source |
| `PUT workflows/<name>` | `{source, base}` | Saves a workflow: a commit on `main` of the repository, then the copy in S3. The answer has `commit`, `committed` and `url`. `base` is the source that the person changed: 409 when `main` has another source |
| `DELETE workflows/<name>` | | Removes a workflow, in the repository and in S3 |
| `GET runs` | | The 100 newest runs |
| `POST runs` | `{workflow, input, session}` | Starts a run. `input` is an object of the inputs of the workflow. `session` is optional: the id of the session that the run works in. Without it, the run makes its own session |
| `GET runs/<id>` | | One run with its workflow activities, its source and its attached files |
| `POST runs/<id>/cancel` | | Cancels a run and the turn of its session |
| `POST runs/<id>/retry` | | Starts a failed run again. The run forks its session before the failed activity and continues in the fork. 409 when the run is not failed |
| `POST runs/<id>/gates/<key>` | `{approved, comment}` | Decides at the gate of a waiting run and starts the run again. `approved` is true or false. 409 when the run does not wait at this gate |
| `GET attached?session=<id>` | | The attached files of a session, each with `name`, `size`, `at`, `turn` and `version` |
| `GET attached/<session>/<name>` | | One attached file as a download |
| `GET tmp?session=<id>` | | The temporary files of a session |
| `GET tmp/<session>/<path>` | | One temporary file as a download |
| `GET sessions/<id>/workspace` | | The work directory of a session: `root`, `branch`, `base` (its release), `release` (the newest release), `is_behind`, `commits`, `changed` and `saved` (the time of the copy in S3) |
| `POST sessions/<id>/resync` | | Puts the work of a session on the newest release. 409 with `files` when Git finds a conflict, and 409 while a turn or a run works in the session |
| `POST publish` | `{root, message}` | Commits a work directory and pushes it to GitHub |
| `POST runs/<id>/events` | `{type, …}` | For the run process: records what the run did |
| `POST tmp` | `{session, files, removed}` | For the hook of the extension: copies the files that a session wrote, and records that its work directory changed |

## The extension

[`extension/durable.py`](../extension/durable.py) gives each session the alias `durable`:

| Call | Result |
| --- | --- |
| `durable.workflows()` | The workflows |
| `durable.run_workflow(name, input, session=None)` | A new run. `input` is an object of the inputs, or a text for the first input. `session` is a session id, or `"current"` for this session: then the run starts its work after this turn |
| `durable.run_status(run_id)` | The state of a run, its workflow activities and its files |
| `durable.workspace()` | The work directory of this session: its release, the newest release, its commits and its changed files |
| `durable.resync()` | Puts the work of this session on the newest release |
| `durable.publish(message)` | A push to GitHub |

The extension has no tool for documents: see [A document is a Vis attachment](#a-document-is-a-vis-attachment).
Its prompt tells the model to use `attach`.

The command `/workflows <name> <input>` starts a run from a session. Without a name,
it lists the workflows.

## The Workflows app

The worker opens one global app of Vis with the name Workflows
([`durable/vis/liveapps/workflows.py`](../durable/vis/liveapps/workflows.py)). Vis web shows each global app behind the
global apps button of its header, with or without an open session. The app has three
tabs:

| Tab | Content |
| --- | --- |
| Run | Select a workflow and its session, give the input and start a run. Then the tab shows the status of the run and its workflow activities. For a waiting run, it names the Gates tab. A failed run has the button Retry in a fork. |
| Gates | The oldest run that waits at a gate: the text of the gate, its document, a field for the comment, and the buttons Approve and Reject. |
| History | The number of runs in progress, completed and failed, and the last 30 runs with their status and their completed workflow activities. |

The worker calls `View.attach` with a global app declaration. One thread reads the actions and updates the app. A
tab is a button with `is_selected`. The app has no Interrupt button, because an app
has no turn to interrupt.

## Read the attached files with the SDK

The Vis SDK gives the files that a session attached: of the whole conversation, of one
turn, of some turns or of the last turn.

```python
from blockether.vis import Attachment, Client, Session

with Client.gateway(url):
    session = Session.get(session_id)
    Attachment.list(session=session)  # the whole conversation
    Attachment.list(turns=-1, session=session)  # the last turn
    Attachment.list(turns=turn_id, session=session)  # one turn
    Attachment.list(turns=[0, -1], session=session)  # first and last turns

    turn = session.send("Write the plan. Attach it as PLAN.md.")
    turn.wait(timeout=600)
    for file in Attachment.list(turns=turn, session=session):
        print(file.turn_id, file.filename, file.version, file.size)
        plan = file.read().decode("utf-8")
```

The list holds only metadata. `Attachment.read` downloads the file. If a session
attaches a file with the same name again, the list includes each version. A file
that a person sent with a request is not in the list. Use `vis-agent` 0.8.0 or
later and a gateway of the same Vis version.

## Limits

Runs and workflows:

- A run that makes its own session starts at once in its own worker. The Lambda quota of the account limits the workers that live at the same time.
- Of the runs in the sessions of one worker, 3 work at the same time. The other runs wait in the queue. A waiting run uses no place.
- A run can work for 8 hours (`VIS_RUN_LIMIT_S`), which is 36 processes. Each worker change and each decision at a gate starts a new process.
- A run can have at most 1000 workflow activities.
- `runs/index.json` holds the 300 newest runs, and `GET runs` returns the 100 newest.
- The name of a workflow and the key of `ctx.gate` have the form `[a-z][a-z0-9_]{1,39}`.
- A workflow file has exactly one function with `@workflow` and at most 200 000 characters.
- The title of a gate has at most 200 characters and its text at most 2000. The comment of a decision has at most 4000 characters.
- `ctx.ask`, `ctx.document` and `ctx.delegate` wait 900 seconds for a turn, if you do not set `timeout=`. The turn of `ctx.delegate` includes the work of its subagents. A subagent that does not complete fails the activity.
- `llm=` of `ctx.ask`, `ctx.document` and `ctx.delegate` names one of the models of the stack (`VIS_MODELS`). `provider=` is necessary only for a gateway with more than one provider.
- The middleware of `@workflow(activities=, requests=)` runs again in each new process of a run. A middleware that changes the text of a request must give the same text each time: if not, the run sends the request again.
- Vis continues one turn in any number of new workers, until the turn is 8 hours old. The Vis setting `turn_resume_limit` changes this time. A turn whose worker stopped three times in sequence without a handoff ends as interrupted.

Files:

- The API copies an attached file to S3 when its size is at most 2 000 000 bytes and its name starts with a letter or a digit and has at most 80 characters: letters, digits, `.`, `_`, `-` and spaces. A larger file stays only in the session.
- The hook copies a written file of at most 1 000 000 bytes. It does not copy `.git`, `__pycache__`, `node_modules`, `.cpcache`, `.venv`, `target`, `.pytest_cache`, `.ruff_cache`, `.clj-kondo` and `.lsp`. It reads at most 20 000 files of a directory.
- A Git bundle for `repo` has at most 100 000 000 bytes. A commit message has at most 200 characters.
- The copy of a work directory in S3 has at most 100 000 000 bytes. For larger work, S3 keeps the last copy that was small enough. The copy does not hold a file that Git ignores.
- The lists of sessions show a session after its first turn. The run dialog of the Workflows page offers at most 100 sessions, and the Workflows app at most 50.
- A model request has at most 5 000 000 bytes and asks for one answer.

Time:

- The `front` function waits 55 seconds for the first part of an answer. Then it answers 504.
- An event stream ends after 870 seconds. The client connects again.
- A worker without work stops after 60 seconds. A worker with work gives the work to a new worker after 810 seconds.
- `sync` keeps the 5 newest releases on EFS.
- The worker removes from EFS a work directory that nothing changed for 14 days. The copy in S3 stays, and the next turn of the session makes the directory again. The directory `work/main` stays.
- CloudWatch keeps the log of each function for 14 days. [S3 is the database](#s3-is-the-database) gives the time for each S3 key.

## Deployment

[`deploy.sh`](../deploy.sh) is safe to run again. It does these steps:

1. Checks that the repository has a `main` branch, and stops when it does not. Turns off GitHub Actions for the repository. Adds the ruleset "main is append-only": on a private repository, the ruleset needs a paid GitHub plan.
2. Builds the image and pushes it to Amazon ECR. ECR keeps the 5 newest images.
3. Stores the secrets in the Parameter Store. It makes the webhook secret and the deploy key. GitHub gets the public half of the deploy key, with write access.
4. Deploys [`template.yaml`](../template.yaml).
5. Adds the webhook to the repository.
6. Starts the first fetch. Starts the worker one time and sends one request to the stack: Lambda loads a new image at the first start, and that start is slow. Then it prints the address of the stack.

| Variable | Default | Use |
| --- | --- | --- |
| `REPOSITORY` | none; necessary | The GitHub repository, as `owner/name` |
| `DURABLE_LLM_URL` | none; necessary at the first run | The base URL of an OpenAI-compatible provider. It must use `https` |
| `DURABLE_LLM_KEY` | none; necessary at the first run | The key of the provider |
| `DURABLE_MODELS` | `glm-5.3`, `gpt-oss-120b`, `qwen3.8-max` | A JSON list of `{name, context, output_limit}`. Set it for each other provider: `llm` refuses a model that is not in the list |
| `STACK` | `durable-lambda` | The name of the stack and the prefix of each resource |
| `DURABLE_MACHINE_NAME` | `Software factory` | The machine name of the gateway, 1 to 64 characters. Vis web and the Vis apps show it for this stack. The worker gets it as `VIS_MACHINE_NAME` |
| `AWS_REGION` | `eu-central-1` | The region |
| `ENGINE` | `docker` | `docker` or `podman`. The stack of this example was made with `podman` |

The script keeps each secret that exists. To change the provider URL or the provider
key, write the parameter `/<stack>/llm-url` or `/<stack>/llm-key` with
`aws ssm put-parameter --overwrite`. The `llm` function reads its parameters when a new
instance starts.

The stack reserves 77 concurrent executions for its functions. AWS keeps 100 for the
other functions of the account, so the Lambda concurrency limit of the account must be
177 or more.

The functions read these optional variables. The template does not set them. To change
one, add it to the `Environment` of the function in `template.yaml`.

| Variable | Default | Function | Use |
| --- | --- | --- | --- |
| `VIS_IDLE_S` | `60` | `worker` | The seconds without work after which a worker stops |
| `VIS_LIFETIME_S` | `900` | `worker`, `front` | The Lambda time limit of the worker. It must be equal to the `Timeout` of the worker in the template |
| `VIS_HANDOFF_MARGIN_S` | `90` | `worker`, `front` | The seconds before the time limit at which a worker gives its work to a new worker |
| `VIS_STREAM_S` | `870` | `front` | The seconds after which an event stream ends |
| `VIS_RUN_LIMIT_S` | `28800` | `worker` | The seconds that one run can work |

To remove the stack:

1. Delete the stack in CloudFormation. This also deletes the EFS file system with each work directory. Their copies stay in the bucket.
2. Empty the bucket with all its versions, then delete it. The bucket stays after the stack. This deletes the copies of the work: publish the work first.
3. Delete the ECR repository and the parameters `/<stack>/*`.
4. Remove the webhook, the deploy key and the ruleset from the GitHub repository.

## The local server

`python -m durable.local` reads these variables. Here the list of models is in `VIS_MODELS`: `deploy.sh` reads `DURABLE_MODELS` and
the stack gives the value to the functions as `VIS_MODELS`.

| Variable | Default | Use |
| --- | --- | --- |
| `DURABLE_LOCAL` | `/tmp/local` | The directory of the data |
| `DURABLE_SEED` | none | The first content of the repository: a clone of the project with a `main` branch, or a directory of files |
| `PORT` | `8080` | The port of the server |

## The package `durable`

Each module has one task. A function imports only the modules of its role.

`settings.py` is the one module that reads the environment. Each path, limit, time and
name of the stack is there, in sections with comments. A constant in another module is
the form of the data of that module, for example the pattern of a route. It is not a
setting. `local.py` is the exception: it sets the environment before the package starts.

The worker calls the Vis gateway with the Vis SDK, and a workflow uses a Vis session for
each model call. The `llm` function is not a model client. It is the only code that has
the provider key, and the only way from the gateway to the provider: the worker has no
route to the internet and no key.

| Module | Task |
| --- | --- |
| [`handler.py`](../durable/handler.py) | The handler of each role. `python -m durable` starts the runtime with the handler that `VIS_ROLE` selects |
| [`lambda_runtime.py`](../durable/lambda_runtime.py) | The Lambda Runtime API |
| [`settings.py`](../durable/settings.py) | Each setting of the stack: the environment, the paths, the limits, the times and the names |
| [`helpers.py`](../durable/helpers.py) | The log, private files and the filter of an archive |
| [`domain.py`](../durable/domain.py) | The rules of the API: the names, the limits, the statuses of a run and the refusals |
| [`aws.py`](../durable/aws.py) | Each call to S3, the Parameter Store and Lambda |
| [`wire.py`](../durable/wire.py) | The form of an answer that goes through S3 |
| [`core.py`](../durable/core.py) | The lease and the checkpoints of the Vis home |
| [`shards.py`](../durable/shards.py) | The shards: the worker of a session or of a run, its calls and its list rows |
| [`git.py`](../durable/git.py) | The `repo` function: the fetch from GitHub and the push to GitHub |
| [`worktree.py`](../durable/worktree.py) | The `sync` function and the directories on EFS: the releases, the work directories and their copy in S3 |
| [`llm.py`](../durable/llm.py) | The `llm` function: it adds the provider key to a model call of the gateway and streams the answer |
| [`worker.py`](../durable/worker.py) | The `worker` function: the loop of the live worker of one shard |
| [`app.py`](../durable/app.py) | The routes of the Software factory API |
| [`dashboard/`](../durable/dashboard) | The `front` function: `front.py` has the pages and the webhook, `relay.py` sends a call to the worker of its shard, `navigator.py` makes the session list of all the shards, `web.py` has the request and the answer |
| [`vis/`](../durable/vis) | What the worker does with Vis: `gateway.py` runs the gateway and calls it with the Vis SDK, `relay.py` answers the calls of a shard, `machine.py` writes the machine of `main` and copies it to each other worker, `broker.py` sends the model calls of the gateway to the `llm` function, `sessions.py` gives each session its work directory, `files.py` copies the files of a session, `registry.py` registers the project, the groups and the apps, `liveapps/` has the Workflows app |
| [`workflows/`](../durable/workflows) | The workflows: `sdk.py` has `@workflow` and `@activity`, `source.py` reads a workflow file, `runs.py` keeps the runs, `process.py` is the process of one run, `client.py` calls the API from that process |
| [`local.py`](../durable/local.py) | All the functions on one computer, without AWS |
