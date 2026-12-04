"""Run the Vis CLI as a Harbor agent on the host.

Select it with the Harbor agent import path ``blockether.vis.evals.agent:VisAgent``.
It runs only in ``blockether.vis.evals.environment:HostEnvironment``. Each trial
starts one CLI process with its own database. With ``--persist`` the
CLI runs the gateway in the same process, so no shared gateway and no operator
extension changes the measurement. The agent writes these files to its logs
directory:

- ``trace.jsonl``: the ``--full-trace-json-stream`` output.
- ``stderr.txt``: the error output of the CLI.
- ``trajectory.json``: the ATIF trajectory of the session.
- ``run.json``: the provider, the model, the exit code and the wall time.

A line with only ``<!-- vis:turn -->`` in the instruction starts the next user
turn. The agent then sends each message as one CLI turn of the same session, with
``--session-id``. ``turns/<n>.json`` keeps the trajectory of turn n, and
``trajectory.json`` joins all turns. Other Harbor agents get the whole text as one
prompt.
"""

from __future__ import annotations

import asyncio
import functools
import json
import os
import shlex
import shutil
import sqlite3
import subprocess
import tempfile
import time
from logging import Logger
from pathlib import Path, PurePosixPath
from typing import ClassVar, NotRequired, Unpack

from harbor.agents.base import BaseAgent
from harbor.agents.capabilities import AgentCapabilities
from harbor.agents.options import AgentOptions
from harbor.environments.base import BaseEnvironment
from harbor.models.agent.context import AgentContext
from harbor.models.task.config import MCPServerConfig
from pydantic import Field
from typing_extensions import TypedDict

from .._backend._install import ensure_installed
from .environment import HostEnvironment
from .grade import RUN_FILE, STDERR_FILE, TRACE_FILE, TRAJECTORY_FILE
from .harbor import split_turns
from .task_evidence import FILE as TASK_EVIDENCE_FILE
from .task_evidence import capture
from .trajectory import load_trajectory as load_vis_trajectory
from .trajectory import merge_trajectories

DEFAULT_COMMAND = "vis-agent"
TURNS_DIR = "turns"
CLASSPATH_TIMEOUT_SEC = 120
_NATIVE_MAGIC = (
    b"\x7fELF",
    b"\xcf\xfa\xed\xfe",
    b"\xfe\xed\xfa\xcf",
    b"\xca\xfe\xba\xbe",
)
_SOURCE_ENGINE = (
    'cd "$VIS_HARBOR_SOURCE" && "$VIS_HARBOR_ENGINE" -Scp "$VIS_HARBOR_CLASSPATH" '
    '-J-Duser.dir="$VIS_HARBOR_WORKSPACE" -M:vis'
)
_NATIVE_ENGINE = '"$VIS_HARBOR_ENGINE" -Duser.dir="$VIS_HARBOR_WORKSPACE"'
_INSTALLED_ENGINE = '"$VIS_HARBOR_ENGINE"'


class VisOptions(AgentOptions):
    """The options that ``--ak key=value`` sets."""

    provider: str | None = Field(
        default=None, description="Vis provider. Wins over the provider in --model."
    )
    model: str | None = Field(
        default=None, description="Vis model. Wins over the model in --model."
    )
    reasoning_effort: str | None = Field(
        default=None, description="Value of the CLI option --reasoning-effort."
    )
    source: str | None = Field(
        default=None, description="Vis checkout to run from source with Clojure."
    )
    clojure: str | None = Field(default=None, description="Clojure CLI executable.")
    native_bin: str | None = Field(
        default=None, description="Raw native Vis executable to run."
    )
    command: str | None = Field(
        default=None, description="Bash prefix that replaces the engine, for tests."
    )
    append_system: str | None = Field(
        default=None,
        description="File whose text each trial adds to the system prompt.",
    )
    global_config: bool = Field(
        default=False,
        description="Read all of ~/.vis, not only the providers and their sign-in.",
    )


@functools.cache
def source_classpath(clojure: str, source: Path) -> str:
    """Resolve the :vis classpath once, with absolute entries for any user.dir."""
    classpath = subprocess.check_output(
        [clojure, "-Spath", "-A:vis"],
        cwd=source,
        text=True,
        timeout=CLASSPATH_TIMEOUT_SEC,
    ).strip()
    return os.pathsep.join(
        entry if os.path.isabs(entry) else str(source / entry)
        for entry in classpath.split(os.pathsep)
    )


@functools.cache
def source_commit(source: Path) -> str | None:
    """Return the commit of the checkout ``source``, or None when git cannot tell."""
    try:
        completed = subprocess.run(
            ["git", "rev-parse", "--short=12", "HEAD"],
            cwd=source,
            capture_output=True,
            text=True,
            timeout=30,
            check=True,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    return completed.stdout.strip() or None


class ProviderUnavailableError(RuntimeError):
    """The provider refused the turn, so the trial measures nothing about Vis."""


SCORED_PROVIDER_CODES = frozenset({"provider_context_overflow"})
"""Provider error codes that the agent causes, so the trial keeps its score.

A conversation that grows past the context window shows how the agent manages
its context, for example that it did not fold. Such a trial fails its checks.
"""


def provider_failure(trace: Path) -> str | None:
    """Return the provider error that ended the turn in ``trace``, or None.

    A provider quota or outage ends the turn with an error block whose code
    starts with ``provider_``. Such a trial is an infrastructure error, not a
    wrong answer. The codes in ``SCORED_PROVIDER_CODES`` are not returned.
    """
    try:
        lines = trace.read_text(encoding="utf-8").splitlines()
    except OSError:
        return None
    for line in reversed(lines):
        try:
            frame = json.loads(line)
        except ValueError:
            continue
        if not isinstance(frame, dict) or frame.get("event") != "result":
            continue
        payload = frame.get("payload")
        content = payload.get("content") if isinstance(payload, dict) else None
        for block in content if isinstance(content, list) else ():
            if not isinstance(block, dict) or block.get("type") != "error":
                continue
            code = str(block.get("code"))
            if code.startswith("provider_") and code not in SCORED_PROVIDER_CODES:
                return f"{code}: {block.get('title') or 'provider error'}"
        return None
    return None


def _session_id(trajectory: Path) -> str | None:
    """Return the session id of the trajectory file, or None."""
    try:
        value = json.loads(trajectory.read_text(encoding="utf-8")).get("session_id")
    except (OSError, ValueError, AttributeError):
        return None
    return value if isinstance(value, str) and value else None


def check_native_binary(path: str) -> None:
    """Refuse a launcher script: the measurement must use the native image."""
    with open(path, "rb") as executable:
        magic = executable.read(4)
    if magic not in _NATIVE_MAGIC:
        raise ValueError("native_bin must be a raw native executable, not a launcher")


class _HarborAgentOptions(TypedDict, extra_items=object):
    logger: NotRequired[Logger | None]
    mcp_servers: NotRequired[list[MCPServerConfig] | None]
    skills_dir: NotRequired[str | None]
    extra_env: NotRequired[dict[str, str] | None]
    load_trajectory: NotRequired[str | Path | None]
    environment_logs_dir: NotRequired[PurePosixPath | None]


class VisAgent(BaseAgent):
    """Harbor agent that runs one Vis CLI session in the host workspace.

    The provider and the model come from the first source that sets them:

    1. The ``provider`` and ``model`` options (``--ak``).
    2. ``--model provider/model``.
    3. ``VIS_PROVIDER`` and ``VIS_MODEL`` in ``--ae`` or in the host environment.

    The engine comes from the first option that is set: ``command``, ``native_bin``
    (``VIS_HARBOR_NATIVE_BIN``), ``source`` (``VIS_HARBOR_SOURCE``). Without them, the
    agent runs the ``vis-agent`` CLI of the SDK's release. When the installed CLI is
    missing or another release, setup downloads that release once into the SDK cache.

    Each trial reads only the project tier of the configuration (``VIS_SOURCES=project``).
    From ``~/.vis`` it then gets the providers and their sign-in, but not the toggles,
    rules, MCP servers or extensions of the operator. ``global_config`` reads all of
    ``~/.vis``. A ``VIS_SOURCES`` value in ``--ae`` wins over both.

    ``append_system`` (``VIS_HARBOR_APPEND_SYSTEM``) names a file. Each trial writes
    its text to ``.vis/APPEND_SYSTEM.md`` in the workspace, so two runs can compare a
    prompt rule on the same tasks. A task that has that file already is an error.
    """

    capabilities: ClassVar[AgentCapabilities] = AgentCapabilities(
        atif=True, reasoning_effort=True
    )
    include_handoff_evidence = False
    options_model = VisOptions

    def __init__(
        self,
        logs_dir: Path,
        model_name: str | None = None,
        **kwargs: Unpack[_HarborAgentOptions],
    ) -> None:
        super().__init__(logs_dir=logs_dir, model_name=model_name, **kwargs)
        options = self.options
        if not isinstance(options, VisOptions):
            raise TypeError("VisAgent needs VisOptions")
        provider = (
            options.provider
            or self._parsed_model_provider
            or self._setting("VIS_PROVIDER")
        )
        model = options.model or self._parsed_model_name or self._setting("VIS_MODEL")
        if not provider or not model:
            raise ValueError(
                "VisAgent needs a provider and a model: use --model provider/model"
            )
        self.provider: str = provider
        self.model: str = model
        self.reasoning_effort: str | None = options.reasoning_effort or self._setting(
            "VIS_REASONING_EFFORT"
        )
        self.clojure: str = (
            options.clojure or self._setting("VIS_HARBOR_CLOJURE") or "clojure"
        )
        native_bin = options.native_bin or self._setting("VIS_HARBOR_NATIVE_BIN")
        self.native_bin: str | None = (
            os.path.abspath(native_bin) if native_bin else None
        )
        source = options.source or self._setting("VIS_HARBOR_SOURCE")
        self.source: Path | None = Path(source).resolve() if source else None
        self.engine_override: str | None = options.command
        self.global_config: bool = options.global_config
        append_system = options.append_system or self._setting(
            "VIS_HARBOR_APPEND_SYSTEM"
        )
        self.append_system: str | None = (
            Path(append_system).read_text(encoding="utf-8") if append_system else None
        )
        self.classpath: str | None = None
        self.installed_command: str | None = None
        self.model_name: str | None = f"{self.provider}/{self.model}"
        self._init_model_info()

    @staticmethod
    def _parse_model_name_for_connection(
        model_name: str, *, skip_model_parsing: bool = False
    ) -> tuple[str | None, str]:
        """Split ``provider/model`` at the first slash.

        A Vis provider ID, such as ``anthropic-coding-plan``, is not a LiteLLM
        provider, so the LiteLLM lookup of Harbor cannot find it.
        """
        provider, slash, model = model_name.partition("/")
        if skip_model_parsing or not slash or not provider or not model:
            return None, model_name
        return provider, model

    @staticmethod
    def name() -> str:
        return "vis"

    def version(self) -> str | None:
        if self.engine_override or self.native_bin or self.source is None:
            return None
        return source_commit(self.source)

    def _setting(self, name: str) -> str | None:
        value = self._extra_env.get(name, os.environ.get(name, ""))
        return value.strip() or None

    def vis_arguments(self) -> list[str]:
        """Return the CLI options before ``--trajectory`` and the prompt."""
        arguments = [
            "--print",
            "--full-trace-json-stream",
            "--provider",
            self.provider,
            "--model",
            self.model,
        ]
        if self.reasoning_effort:
            arguments += ["--reasoning-effort", self.reasoning_effort]
        return [*arguments, "--persist"]

    def shell_command(self) -> str:
        """Return the bash command of one CLI turn.

        Paths and the prompt stay in environment variables. Then the path
        translation of the host environment cannot change them. A later turn
        continues the session in ``VIS_HARBOR_SESSION_ID``. Each turn appends to the
        trace and the error output.
        """
        if self.engine_override:
            engine = self.engine_override
        elif self.native_bin:
            engine = _NATIVE_ENGINE
        elif self.source is not None:
            engine = _SOURCE_ENGINE
        else:
            engine = _INSTALLED_ENGINE
        arguments = " ".join(shlex.quote(item) for item in self.vis_arguments())
        return (
            "unset VIS_GATEWAY_URL; "
            f"{engine} {arguments} "
            '${VIS_HARBOR_SESSION_ID:+--session-id "$VIS_HARBOR_SESSION_ID"} '
            '--trajectory "$VIS_HARBOR_AGENT_LOGS/$VIS_HARBOR_TRAJECTORY" '
            '"$VIS_HARBOR_PROMPT" '
            f'>> "$VIS_HARBOR_AGENT_LOGS/{TRACE_FILE}" '
            f'2>> "$VIS_HARBOR_AGENT_LOGS/{STDERR_FILE}"'
        )

    def process_env(
        self,
        instruction: str,
        runtime: Path,
        *,
        trajectory: str = TRAJECTORY_FILE,
        session_id: str | None = None,
    ) -> dict[str, str]:
        """Return the variables of one CLI turn, with a database for this trial.

        ``trajectory`` is the trajectory path relative to the agent logs. With
        ``session_id``, the turn continues that session.
        """
        env = dict(self._extra_env)
        env["VIS_HARBOR_TRAJECTORY"] = trajectory
        if session_id:
            env["VIS_HARBOR_SESSION_ID"] = session_id
        env["VIS_DB_PATH"] = str(runtime / "vis.mdb")
        env["VIS_EXTENSIONS_DIR"] = self._setting("VIS_EXTENSIONS_DIR") or str(
            runtime / "extensions"
        )
        if not self.global_config:
            env.setdefault("VIS_SOURCES", "project")
        env["VIS_HARBOR_PROMPT"] = instruction
        if self.native_bin:
            env["VIS_HARBOR_ENGINE"] = self.native_bin
        elif self.source is not None:
            env["VIS_HARBOR_ENGINE"] = self.clojure
            env["VIS_HARBOR_SOURCE"] = str(self.source)
        else:
            env["VIS_HARBOR_ENGINE"] = self.installed_command or DEFAULT_COMMAND
        if self.classpath is not None:
            env["VIS_HARBOR_CLASSPATH"] = self.classpath
        return env

    async def setup(self, environment: BaseEnvironment) -> None:
        if not isinstance(environment, HostEnvironment):
            raise TypeError(
                "VisAgent runs only in blockether.vis.evals.environment:HostEnvironment"
            )
        if self.engine_override:
            return
        if self.native_bin:
            check_native_binary(self.native_bin)
            return
        if self.source is not None:
            self.classpath = await asyncio.to_thread(
                source_classpath, self.clojure, self.source
            )
            return
        self.installed_command = await asyncio.to_thread(ensure_installed)

    async def run(
        self, instruction: str, environment: BaseEnvironment, context: AgentContext
    ) -> None:
        turns = split_turns(instruction)
        if self.append_system is not None:
            if not isinstance(environment, HostEnvironment):
                raise TypeError("append_system needs the HostEnvironment workspace")
            self._write_append_system(Path(environment.workspace))
        runtime = Path(tempfile.mkdtemp(prefix="vis_harbor_runtime_"))
        record = {
            "provider": self.provider,
            "model": self.model,
            "reasoning_effort": self.reasoning_effort,
            "exit_code": None,
            "wall_s": None,
            "is_cancelled": False,
        }
        started = time.monotonic()
        if len(turns) > 1:
            record["turns"] = []
        try:
            if len(turns) == 1:
                result = await environment.exec(
                    self.shell_command(), env=self.process_env(instruction, runtime)
                )
                record["exit_code"] = result.return_code
            else:
                await self._run_turns(turns, environment, runtime, record)
        except asyncio.CancelledError:
            record["is_cancelled"] = True
            raise
        finally:
            record["wall_s"] = round(time.monotonic() - started, 3)
            self.logs_dir.mkdir(parents=True, exist_ok=True)
            if len(turns) > 1:
                self._join_turns()
            (self.logs_dir / RUN_FILE).write_text(json.dumps(record, indent=2) + "\n")
            try:
                self._capture_task_evidence(runtime)
            finally:
                shutil.rmtree(runtime, ignore_errors=True)
            self.populate_context_post_run(context)
        if failure := provider_failure(self.logs_dir / TRACE_FILE):
            raise ProviderUnavailableError(failure)

    def _capture_task_evidence(self, runtime: Path) -> None:
        session_id = _session_id(self.logs_dir / TRAJECTORY_FILE)
        if session_id is None:
            return
        home = Path(self._setting("VIS_HOME") or "~/.vis").expanduser()
        try:
            evidence = capture(
                session_id,
                home,
                runtime / "vis.mdb" / "store.db",
                include_handoff=self.include_handoff_evidence,
            )
            (self.logs_dir / TASK_EVIDENCE_FILE).write_text(json.dumps(evidence) + "\n")
        except (OSError, sqlite3.Error) as failure:
            self.logger.warning("Cannot collect Task evidence: %s", failure)

    def _write_append_system(self, workspace: Path) -> None:
        target = workspace / ".vis" / "APPEND_SYSTEM.md"
        if target.exists():
            raise ValueError(
                "append_system cannot replace the .vis/APPEND_SYSTEM.md of the task"
            )
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(self.append_system or "", encoding="utf-8")

    async def _run_turns(
        self,
        turns: list[str],
        environment: BaseEnvironment,
        runtime: Path,
        record: dict,
    ) -> None:
        """Send each message as one turn of one session; stop at a failed turn."""
        (self.logs_dir / TURNS_DIR).mkdir(parents=True, exist_ok=True)
        session_id = None
        for number, message in enumerate(turns, start=1):
            name = f"{TURNS_DIR}/{number}.json"
            env = self.process_env(
                message, runtime, trajectory=name, session_id=session_id
            )
            result = await environment.exec(self.shell_command(), env=env)
            record["exit_code"] = result.return_code
            record["turns"].append({"exit_code": result.return_code})
            if result.return_code != 0 or provider_failure(self.logs_dir / TRACE_FILE):
                return
            if session_id is None:
                session_id = _session_id(self.logs_dir / name)
            if session_id is None:
                raise RuntimeError("the first turn wrote no persisted session id")

    def _join_turns(self) -> None:
        """Write ``trajectory.json`` from the trajectories of the finished turns."""
        documents = []
        number = 1
        while (path := self.logs_dir / TURNS_DIR / f"{number}.json").is_file():
            try:
                documents.append(json.loads(path.read_text(encoding="utf-8")))
            except (OSError, ValueError) as error:
                self.logger.warning("Cannot read %s: %s", path, error)
                break
            number += 1
        if documents:
            merged = merge_trajectories(documents)
            (self.logs_dir / TRAJECTORY_FILE).write_text(
                json.dumps(merged, indent=2) + "\n", encoding="utf-8"
            )

    def populate_context_post_run(self, context: AgentContext) -> None:
        """Copy the token and cost totals of the trajectory into ``context``."""
        path = self.logs_dir / TRAJECTORY_FILE
        if not path.is_file():
            return
        # Harbor calls this hook outside the error handling of a trial. An exception
        # here stops the whole job, so a trajectory that cannot be read only loses
        # its totals.
        try:
            trajectory = load_vis_trajectory(path, strict=False)
        except Exception as error:
            self.logger.warning("Cannot read %s: %s", path, error)
            return
        metrics = trajectory.final_metrics
        if metrics is None:
            return
        context.n_input_tokens = metrics.total_prompt_tokens
        context.n_cache_tokens = metrics.total_cached_tokens
        context.n_output_tokens = metrics.total_completion_tokens
        context.cost_usd = metrics.total_cost_usd
