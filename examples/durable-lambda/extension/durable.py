"""Vis entrypoint of the Software factory extension.

It gives every session of Software factory three things:

- A copy in S3 of each file that a step wrote in the work directory or in `/tmp`.
  The copy is temporary: S3 removes it after 7 days. Each step also tells the worker
  that the work directory changed, so the worker copies its Git work to S3.
- The `/tmp` files of a session on each worker: a new worker starts with another `/tmp`,
  so the first step of a session gets its files from their copies.
- The `durable` tools: list and start workflows, read a run with `run_status`, put the
  work directory on the newest release, and publish its commits to GitHub.
- The `/workflows` command, which starts a workflow. The Workflows app of Vis is not here:
  the worker owns it (`durable/vis/liveapps/workflows.py`), because a global app belongs to no session.

The extension has no AWS credentials in its environment (code of a session can read
those of the worker process: see the README). It calls the Software factory API of the worker on
the loopback interface. The file needs only the standard library and the Vis SDK.

A document of a session is a native Vis attachment: the model calls `attach`. The
extension adds no tool for it. The API copies each attached file to S3 for the pages.
"""

import base64
import json
import logging
import os
import stat
import threading
import urllib.error
import urllib.parse
import urllib.request
from concurrent.futures import ThreadPoolExecutor

from blockether import vis

LOG = logging.getLogger("durable")
# The one operation that runs an op hook. A Python block covers every write, through
# `edit`, `show` or a plain `open`, so no other name is needed here.
STEPS = ["py3"]
# Directories that are not the work of a session.
SKIPPED = {".git", "__pycache__", "node_modules", ".cpcache", ".venv", "target", ".pytest_cache", ".ruff_cache", ".clj-kondo", ".lsp"}
# Entries of /tmp that belong to the worker (it names them) or to Vis and the tools.
PRIVATE_TMP = set(os.environ.get("DURABLE_PRIVATE_TMP", "").split(":"))
INTERNAL_TMP = (".", "vis-gateway-", "vis-turn-trace-", "vis-lang-", "uv-", "hsperfdata_")
FILE_LIMIT, CALL_LIMIT, SCAN_LIMIT = 1_000_000, 4_000_000, 20_000
# For each directory: the size and the time of its files at the last scan.
_seen = {}
_lock = threading.Lock()
# The sessions that have their /tmp files in this gateway process.
_restored = set()
_restoring = threading.Lock()


def call(method, path, body=None, timeout=120):
    """Call the Software factory API and return the bytes of the answer.

    The gateway loads this file alone, without the `durable` package of the worker.
    Thus it cannot share this call with `durable/workflows/client.py`.
    """
    data = None if body is None else json.dumps(body).encode()
    address = os.environ["DURABLE_BROKER"] + "/dashboard/api/" + path
    request = urllib.request.Request(address, data, {"content-type": "application/json"}, method=method)
    try:
        with urllib.request.urlopen(request, timeout=timeout) as answer:
            return answer.read()
    except urllib.error.HTTPError as failure:
        try:
            found = json.loads(failure.read())
            # A refused resync names the files that Git could not merge.
            message = found["error"] + "".join(f"\n- {name}" for name in found.get("files") or [])
        except (ValueError, KeyError, TypeError):
            message = f"HTTP {failure.code}"
        raise RuntimeError(message) from None


def api(method, path, body=None, timeout=120):
    """Call the Software factory API and return the JSON answer."""
    return json.loads(call(method, path, body, timeout) or b"null")


def _session_id():
    """Return the session of this step, or None when a step runs outside a session."""
    try:
        return vis.Session.current().id
    except RuntimeError:
        return None


# -- copy the written files to S3 ----------------------------------------------


def _roots():
    """Return the label and the path of each directory that a session writes in."""
    return {"project": str(vis.context.workspace_root()), "tmp": "/tmp"}


def _private(name):
    return name in PRIVATE_TMP or name.startswith(INTERNAL_TMP)


def _scan(label, root):
    """Return the size and the time of each file below root."""
    found = {}
    for folder, folders, names in os.walk(root):
        private = _private if label == "tmp" and folder == root else (lambda name: False)
        folders[:] = [f for f in folders if f not in SKIPPED and not private(f)]
        for name in names:
            if private(name):
                continue
            path = os.path.join(folder, name)
            try:
                info = os.lstat(path)
            except OSError:
                continue
            # A link can name a file outside the directory: copy only regular files.
            if not stat.S_ISREG(info.st_mode):
                continue
            found[os.path.relpath(path, root)] = (info.st_size, info.st_mtime_ns)
            if len(found) >= SCAN_LIMIT:
                return found
    return found


def _restore(session):
    """Write the `/tmp` files of a session from their copies in S3. Return the paths of the written files.

    A file stays when this worker has it and its copy is not newer. Thus a second
    restore changes nothing, and a newer file of another session with the same name stays.
    """
    root = _roots()["tmp"]

    def write(item):
        label, _, path = item["name"].partition("/")
        target = os.path.join(root, path)
        if label != "tmp" or not path or ".." in path.split("/") or _private(path.split("/")[0]):
            return None
        try:
            if os.lstat(target).st_mtime >= item["at"]:
                return None
        except OSError:
            pass
        try:
            data = call("GET", f"tmp/{session}/" + urllib.parse.quote(item["name"]))
            os.makedirs(os.path.dirname(target), exist_ok=True)
            # A link in the path can name a directory outside /tmp.
            if os.path.commonpath([root, os.path.realpath(os.path.dirname(target))]) != root:
                return None
            # A private name: no scan sees the file before it is complete.
            part = os.path.join(root, f".durable-{threading.get_ident()}")
            with open(part, "wb") as file:
                file.write(data)
            os.utime(part, (item["at"], item["at"]))
            os.replace(part, target)
        except (OSError, RuntimeError):
            return None
        return path

    with ThreadPoolExecutor(8) as pool:
        return [path for path in pool.map(write, api("GET", "tmp?session=" + session)["files"]) if path]


PROMPT = """Software factory runs on AWS Lambda. The work directory of this session is its own clone of the GitHub repository of Software factory. S3 keeps a copy of its Git work.
- There is no internet access. Do not install packages.
- `attach(text.encode(), "SPEC.md")` saves a document. Use it for each document that a person asks for. Software factory shows each attached file on its pages.
- `list_attachments()` lists the documents of the session and `read_attachment(name)` returns the bytes of one. Attach a new version with the same name.
- `durable.publish(message)` commits the work and pushes it to GitHub. Use it only when a person asks to publish.
- `durable.workspace()` shows if the directory is behind the newest release. `durable.resync()` puts the work on the newest release.
- `durable.workflows()` and `durable.run_workflow(name, input)` list and start the workflows. A run makes its own session. With `session="current"` it works in this session after this turn."""

ext = vis.Extension(
    "durable",
    description="Software factory on AWS Lambda: workflows, a work directory for each session with a copy in S3, and publishing to GitHub.",
    alias="durable",
    prompt=PROMPT,
)


@ext.hook(when="before", op=STEPS)
def before_step(step):
    """Give a session its `/tmp` files before its first step, and remember the files, so the first copy holds only new work."""
    try:
        session, written = _session_id(), []
        with _restoring:
            if session and session not in _restored:
                written = _restore(session)
                _restored.add(session)
        with _lock:
            for label, root in _roots().items():
                if root not in _seen:
                    _seen[root] = _scan(label, root)
                elif label == "tmp":
                    # Another session made the first scan: a restored file is not new work.
                    for path in written:
                        info = os.lstat(os.path.join(root, path))
                        _seen[root][path] = (info.st_size, info.st_mtime_ns)
    except Exception:  # noqa: BLE001 - a copy error must never stop a step
        LOG.exception("durable: before %s", step.get("op"))


@ext.hook(when="after", op=STEPS)
def after_step(step):
    """Copy each file that changed to `tmp/<session>/` in S3, and report the step to the worker."""
    session = _session_id()
    if not session:
        return
    try:
        with _lock:
            changes = []
            for label, root in _roots().items():
                current = _scan(label, root)
                previous = _seen.get(root, current)
                _seen[root] = current
                changed = [path for path, state in current.items() if previous.get(path) != state]
                removed = [f"{label}/{path}" for path in previous if path not in current]
                changes.append((label, root, changed, removed))
        sent = [_copy(session, label, root, changed, removed) for label, root, changed, removed in changes]
        if not any(sent):
            # A step can change only the Git data, as a commit does. The worker gets a report of each step.
            api("POST", "tmp", {"session": session})
    except Exception:  # noqa: BLE001 - a copy error must never stop a step
        LOG.exception("durable: after %s", step.get("op"))


def _copy(session, label, root, changed, removed):
    """Send the changed files of one directory to the API, in calls of at most CALL_LIMIT bytes. Return True after a call."""
    batch, size, is_sent = [], 0, False
    for path in changed:
        try:
            with open(os.open(os.path.join(root, path), os.O_RDONLY | os.O_NOFOLLOW), "rb") as file:
                if os.fstat(file.fileno()).st_size > FILE_LIMIT:
                    continue
                data = file.read(FILE_LIMIT + 1)
        except OSError:
            continue
        if len(data) > FILE_LIMIT:
            continue
        if size + len(data) > CALL_LIMIT and batch:
            api("POST", "tmp", {"session": session, "files": batch})
            batch, size, is_sent = [], 0, True
        batch.append({"path": f"{label}/{path}", "data": base64.b64encode(data).decode()})
        size += len(data)
    if batch or removed:
        api("POST", "tmp", {"session": session, "files": batch, "removed": removed})
        is_sent = True
    return is_sent


# -- tools ----------------------------------------------------------------------


def _run(name, value, session=None):
    """Start a run of a workflow and return the run. The input is a dict, a JSON text or a plain text.

    Without a session, the run makes its own session. `current` names the session of this step.
    """
    if session == "current":
        session = _session_id()
        if not session:
            raise RuntimeError("this step has no session")
    return api("POST", "runs", {"workflow": name, "input": value or {}, "session": session})


def _present(headline, summary, *content, **options):
    return vis.activity.ActivityPresentation(headline, str(summary)[:500], tuple(content), **options)


def _failure(headline, error):
    return _present(headline, f"Failed: {error}", verdict="failed")


def render_workflows(phase, args, kwargs, result, error):
    if phase == "failure":
        return _failure("List workflows", error)
    if phase != "success":
        return None
    rows = [(flow["name"], flow["title"], ", ".join(step["title"] for step in flow["activities"])) for flow in result]
    table = vis.activity.ActivityTable(("Name", "Title", "Activities"), tuple(rows)) if rows else vis.activity.ActivityText("No workflows.")
    return _present("List workflows", f"{len(result)} workflows in Software factory", table)


def render_run(phase, args, kwargs, result, error):
    name = (args[0] if args else kwargs.get("name")) or "workflow"
    if phase == "failure":
        return _failure(f"Start workflow {name}", error)
    if phase != "success":
        return _present(f"Start workflow {name}", "Starting the run")
    text = json.dumps(result["input"], indent=2)
    return _present(f"Start workflow {name}", f"Run {result['id'][:8]} of {result['title']} is {result['status']}", vis.activity.ActivityCode(text, language="json"), outcome=result["status"])


def render_status(phase, args, kwargs, result, error):
    if phase == "failure":
        return _failure("Read workflow run", error)
    if phase != "success":
        return None
    rows = [(step["title"], step["status"], ", ".join(step["files"])) for step in result["activities"]]
    table = vis.activity.ActivityTable(("Activity", "Status", "Files"), tuple(rows)) if rows else vis.activity.ActivityText("No activity started.")
    return _present(f"Workflow run {result['id'][:8]}", f"{result['title']} is {result['status']}", table, outcome=result["status"])


def _directory(result):
    """Describe a work directory in one line."""
    release = f"release {result['base'][:12]}" + (f", behind release {result['release'][:12]}" if result["is_behind"] else ", the newest release")
    return f"{release}, {result['commits']} commit(s), {result['changed']} changed file(s)"


def render_workspace(phase, args, kwargs, result, error):
    if phase == "failure":
        return _failure("Read the work directory", error)
    return _present("Read the work directory", _directory(result), outcome="behind" if result["is_behind"] else "current") if phase == "success" else None


def render_resync(phase, args, kwargs, result, error):
    if phase == "failure":
        return _failure("Resync with the repository", error)
    if phase != "success":
        return _present("Resync with the repository", "Putting the work on the newest release")
    did = "The work is on the newest release" if result["resynced"] else "The directory had the newest release"
    return _present("Resync with the repository", f"{did}: {_directory(result)}", outcome="resynced" if result["resynced"] else "current")


def render_publish(phase, args, kwargs, result, error):
    if phase == "failure":
        return _failure("Publish to GitHub", error)
    if phase != "success":
        return _present("Publish to GitHub", "Pushing the commits of the project")
    where = "the main branch" if result["merged"] else f"the branch {result['branch']}"
    did = f"Pushed {result['commits']} commit(s) to {where}" if result["pushed"] else f"Nothing to push, because {where} has the commits"
    text = f"{did}: [{result['sha'][:12]}]({result['url']})"
    return _present("Publish to GitHub", text, summary_format="markdown", outcome=result["branch"])


class Durable:
    """The tools of Software factory. The sandbox has them as `durable.<name>`."""

    @ext.method(activity=vis.activity.Activity(label="List workflows", render=render_workflows, show_start=False))
    def workflows(self) -> list:
        """List the workflows of Software factory with their inputs and activities."""
        return api("GET", "workflows")["workflows"]

    @ext.method(tag="mutation", activity=vis.activity.Activity(label="Start workflow", render=render_run))
    def run_workflow(self, name: str, input: dict | str | None = None, session: str | None = None) -> dict:  # noqa: A002 - the tool argument is `input`
        """Start a run of a workflow. `input` is a dict of its inputs, or a text for its first input.

        Without `session`, the run works in its own new Vis session and directory. With
        the id of a session, or with `"current"` for this session, the run works in that
        session and in its directory: it starts when the turn of the session ends. This
        call returns at once with the run id. Read the progress with `run_status`.
        """
        return _run(name, input, session)

    @ext.method(activity=vis.activity.Activity(label="Read workflow run", render=render_status, show_start=False))
    def run_status(self, run_id: str) -> dict:
        """Return a run: its status, its activities with their results, and its files."""
        run = api("GET", f"runs/{run_id}")
        run.pop("source", None)
        return run

    @ext.method(activity=vis.activity.Activity(label="Read the work directory", render=render_workspace, show_start=False))
    def workspace(self) -> dict:
        """Return the work directory of this session: its release, the newest release, its commits and its changed files."""
        return api("GET", f"sessions/{vis.Session.current().id}/workspace")

    @ext.method(tag="mutation", activity=vis.activity.Activity(label="Resync with the repository", render=render_resync))
    def resync(self) -> dict:
        """Put the work of this session on the newest release of the repository.

        The commits of the session move to the release with a rebase, and the files that
        are not committed go on them again. When Git finds a conflict, the directory
        stays as it was and the error names the files.
        """
        return api("POST", f"sessions/{vis.Session.current().id}/resync", {"is_own_turn": True}, timeout=300)

    @ext.method(tag="external", activity=vis.activity.Activity(label="Publish to GitHub", render=render_publish))
    def publish(self, message: str) -> dict:
        """Commit the work in the directory of this session and push it to the GitHub repository of Software factory.

        The push goes to the main branch. When main moved, it goes to a new branch
        `durable/<id>`. The result names the branch, the commit and its URL.
        """
        return api("POST", "publish", {"root": str(vis.context.workspace_root()), "message": message}, timeout=300)


# -- the /workflows command ------------------------------------------------------


@ext.slash(
    "workflows",
    description="Start a workflow of Software factory, or list the workflows.",
    usage="/workflows [name] [input]",
)
def start_workflow(ctx):
    """Start a run with `/workflows <name> <input>`, or list the workflows."""
    flows = api("GET", "workflows")["workflows"]
    names = ", ".join(flow["name"] for flow in flows)
    words = ctx.get("args") or []
    if not words:
        return vis.slash.ok(f"{len(flows)} workflows", f"Open **Workflows** with the global apps button in the header of Vis, or start one with `/workflows <name> <input>`. Workflows: {names}.")
    if words[0] not in {flow["name"] for flow in flows}:
        return vis.slash.error(f"No workflow {words[0]}", "Workflows: " + names)
    run = _run(words[0], " ".join(words[1:]))
    return vis.slash.ok(f"Run {run['id'][:8]} of {run['title']} started", "Open **Workflows** with the global apps button in the header of Vis to follow it.", {"run_id": run["id"]})


ext.expose(Durable(), name="durable")
