"""Harbor Vis agent for the synthetic session benchmark."""

import json
import os
import shlex
import subprocess
from pathlib import Path

from blockether.vis.evals.agent import VisAgent, source_classpath
from blockether.vis.evals.environment import HARNESS_CONFIG, HARNESS_DIRECTORY

HERE = Path(__file__).resolve().parent
TASKS = HERE / "tasks"
SID = "10200000-0000-4000-8000-000000000001"
TURN = "10200000-0000-4000-8001-000000000002"


def journal(kind):
    """Return scoped events and adjacent distractors using the gateway wire shape."""
    if kind not in {"wait", "origin", "task", "log"}:
        return []
    task = {"id": "t1", "kind": "bash", "session_id": SID, "name": "Check release",
            "origin": {"turn": 2, "iteration": 2}, "started_at": 1746139203000,
            "view_ids": [], "detached": False}
    rows = [
        {"type": "turn.started", "request_kind": "council" if kind == "origin" else "user"},
        {"type": "turn.progress", "iteration": 2, "progress": "provider-wait", "connection": "silent", "awaiting_output": True, "silent_ms": 18000},
        {"type": "task.started", "task": {**task, "state": "running"}},
        {"type": "turn.progress", "iteration": 2, "progress": "provider-wait", "connection": "silent", "awaiting_output": True, "silent_ms": 47000},
        {"type": "task.ended", "task": {**task, "state": "failed"}},
        {"type": "turn.completed", "status": "done"} if kind in {"task", "origin"}
        else {"type": "turn.failed", "status": "error"},
        {"type": "turn.started", "turn_id": "10200000-0000-4000-8001-000000000003", "position": 3, "request_kind": "user"},
    ]
    return [{"session_id": SID, "seq": n, "ts": 1746139200000 + n * 1000,
             **({"position": 2, "turn_id": TURN} if row["type"].startswith("turn.") else {}), **row}
            for n, row in enumerate(rows, 1)]


def write_fallback(workspace, home, kind):
    """Install the same fake journal at the host and the documented fallback path."""
    if rows := journal(kind):
        body = "".join(json.dumps(row) + "\n" for row in rows)
        base = home / "gateway" / "events"
        base.mkdir(parents=True, exist_ok=True)
        (base / f"{SID}.ndjson").write_text(body, encoding="utf-8")
    source = workspace / "diagnostics" / "vis.log"
    if kind == "log":
        base = home / "logs"
        base.mkdir(parents=True, exist_ok=True)
        (base / "vis.log").write_bytes(source.read_bytes())


def link_sign_in(home, auth_home):
    """Link the provider sign-in files into the trial home; a token refresh writes the target."""
    for source in auth_home.glob("*-auth.json*"):
        target = home / source.name
        if not target.is_symlink():
            target.symlink_to(source)


def deny_answers(workspace, *directories):
    """Refuse, in the jail of the trial, each directory where the agent can find an answer.

    The state directory of the operator is always one of them. A source that grants `~/.vis`
    or the temporary directory to each jail then keeps the trial isolated too.
    """
    denied = [path.resolve() for path in (Path.home() / ".vis", *directories)]
    for path in denied:
        if workspace.resolve().is_relative_to(path):
            raise ValueError(f"The trial workspace is in {path}: set TMPDIR to a directory outside it")
    file = workspace / HARNESS_DIRECTORY / HARNESS_CONFIG
    config = json.loads(file.read_text(encoding="utf-8"))
    rules = config["jail"]["filesystem"]
    for key in ("deny_read", "deny_write"):
        rules[key].extend(str(path) for path in denied if str(path) not in rules[key])
    file.write_text(json.dumps(config, indent=2) + "\n", encoding="utf-8")


class InspectionAgent(VisAgent):
    """Seed once before the first measured model call and capture its accounting."""

    answer = ""

    @property
    def include_handoff_evidence(self):
        return self.kind == "handoff"

    def vis_arguments(self):
        return [*super().vis_arguments(), "--toggles", "introspection=true,council=true,subagents=true"]

    def process_env(self, instruction, runtime, **kwargs):
        values = super().process_env(instruction, runtime, **kwargs)
        home = runtime / "home"
        values.update(VIS_HOME=str(home), VIS_BENCH_KIND=self.kind, VIS_BENCH_ANSWER=self.answer)
        if self.kind == "handoff" and "VIS_HARBOR_SESSION_ID" not in values:
            values["VIS_HARBOR_SESSION_ID"] = SID
        write_fallback(self.workspace, home, self.kind)
        # Config holds an environment reference, never a credential value.
        home.mkdir(parents=True, exist_ok=True)
        provider = {"id": self.provider, "models": [self.model]}
        if self.auth_home is None:
            provider["api_key"] = "${VIS_BENCH_API_KEY}"
        else:
            link_sign_in(home, self.auth_home)
        config = {"providers": [provider]}
        (home / "config.yml").write_text(json.dumps(config) + "\n", encoding="utf-8")
        return values

    async def setup(self, environment):
        await super().setup(environment)
        task = environment.environment_dir.parent / "tests" / "fixture.json"
        fixture = json.loads(task.read_text(encoding="utf-8"))
        self.kind = fixture["kind"]
        self.answer = fixture.get("answer", "")
        self.workspace = environment.workspace
        deny_answers(self.workspace, TASKS, self.logs_dir.parents[2])
        auth_home = os.environ.get("VIS_BENCH_AUTH_HOME")
        self.auth_home = Path(auth_home).expanduser().resolve(strict=True) if auth_home else None
        if self.auth_home is None and not os.environ.get("VIS_BENCH_API_KEY"):
            raise ValueError("Set VIS_BENCH_API_KEY or VIS_BENCH_AUTH_HOME for the paid trial route")
        source = Path(os.environ["VIS_BENCH_SOURCE"]).resolve(strict=True)
        self.fixture_cp = source_classpath(self.clojure, source)

    def harness_command(self, name):
        form = "(load-file " + json.dumps(str(HERE / name)) + ")"
        return shlex.join([self.clojure, "-Scp", self.fixture_cp, "-M", "-e", form])

    def shell_command(self):
        prelude = (
            'export VIS_BENCH_ROOT="$VIS_HARBOR_WORKSPACE" VIS_BENCH_DB="$VIS_DB_PATH"; '
            'unset VIS_GATEWAY_URL; '
        )
        if self.kind != "resume":
            prelude += f'{self.harness_command("seed.clj")} > /dev/null || exit $?; '
        return prelude + super().shell_command()

    def _capture_task_evidence(self, runtime):
        # The parent must not read the operator’s real journal.
        from blockether.vis.evals.agent import _session_id
        from blockether.vis.evals.grade import TRAJECTORY_FILE
        from blockether.vis.evals.task_evidence import FILE, capture

        sid = _session_id(self.logs_dir / TRAJECTORY_FILE)
        db_dir = runtime / "vis.mdb"
        if sid is None:
            return
        evidence = capture(sid, runtime / "home", db_dir / "store.db",
                           include_handoff=self.include_handoff_evidence)
        (self.logs_dir / FILE).write_text(json.dumps(evidence) + "\n", encoding="utf-8")
        # The collector sees only the just-finished trial's DB; never copy it.
        command = shlex.split(self.harness_command("accounting.clj"))
        env = dict(os.environ, VIS_HOME=str(runtime / "home"),
                   VIS_BENCH_DB=str(db_dir), VIS_BENCH_SID=sid)
        try:
            result = subprocess.run(command, env=env, capture_output=True, check=True,
                                    text=True, timeout=90, cwd=self.workspace)
            prefix = "VIS_BENCH_ACCOUNTING "
            accounting = json.loads(next(line[len(prefix):] for line in result.stdout.splitlines()
                                         if line.startswith(prefix)))
        except (subprocess.SubprocessError, OSError, StopIteration, ValueError) as error:
            self.logger.warning("Prompt accounting unavailable (%s)", type(error).__name__)
        else:
            (self.logs_dir / "prompt-accounting.json").write_text(
                json.dumps(accounting) + "\n", encoding="utf-8")
