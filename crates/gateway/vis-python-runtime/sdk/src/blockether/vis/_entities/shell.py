"""Shell processes that belong to a Vis session."""

from __future__ import annotations

import base64
import builtins
import functools
from collections.abc import Awaitable, Callable, Generator, Mapping, Sequence
from typing import TYPE_CHECKING, Literal, TypeAlias, TypedDict, cast

import blockether.vis as _vis
from blockether.vis import _binding
from blockether.vis._binding import Binding
from blockether.vis._contracts import validate
from blockether.vis._ops import Entity, Maker, entity_binding, operation
from blockether.vis._shell_result import ShellResult

if TYPE_CHECKING:
    from blockether.vis._backend import Args, OperationId
    from blockether.vis._types_generated import SdkShell, SdkShellList
    from blockether.vis._wire import JSONValue


class ShellStatus(TypedDict, total=False):
    """The status of one Shell process."""

    id: str
    shell: Literal["bash", "pwsh"]
    status: str


def _shell_result(raw: SdkShell | None, _maker: Maker) -> ShellResult | None:
    return None if raw is None else ShellResult(cast("dict[str, JSONValue]", raw))


def _stream(stub: Callable[[Shell], str]) -> Callable[[Shell], str]:
    """Read the whole text of the stream that `stub` names."""

    def request(shell: Shell, binding: Binding) -> tuple[OperationId, Args, Binding]:
        session = shell._data.get("session_id") or _binding.session_id(binding, None)
        args = {"self": shell._data, "session": session, "stream": stub.__name__}
        return "Shell._text", cast("Args", args), binding

    @functools.wraps(stub)
    def read(self: Shell) -> str:
        binding = entity_binding(self, "sync") or _binding.get("sync")
        return cast(str, binding.backend.call(*request(self, binding)))

    @functools.wraps(stub)
    async def aread(self: Shell) -> str:
        binding = entity_binding(self, "async") or _binding.get("async")
        if (started := getattr(self, "_started", None)) is not None:
            await started
        return cast(str, await binding.backend.acall(*request(self, binding)))

    vars(read)["__vis_async__"] = aread
    return read


def _shell_list(raw: SdkShellList | list[SdkShell], maker: Maker) -> list[Shell]:
    return maker.many(Shell, raw["shell"] if isinstance(raw, dict) else raw)


def _validate_start(args: Args) -> None:
    stdin, cwd, env = args["stdin"], args["cwd"], args["env"]
    if isinstance(stdin, (bytes, bytearray, memoryview)):
        # JSON carries text only, so the bytes go as base64.
        text = base64.b64encode(bytes(stdin)).decode("ascii")
        args["stdin"] = cast(str, {"base64": text})
    elif stdin is not None and not isinstance(stdin, str):
        raise ValueError("Shell stdin must be text, bytes or None")
    if type(args["is_tty"]) is not bool:
        raise ValueError("Shell is_tty must be a bool")
    if type(args["is_stdin_open"]) is not bool:
        raise ValueError("Shell is_stdin_open must be a bool")
    words = args["args"]
    if isinstance(words, (str, bytes, bytearray)) or not all(
        isinstance(word, str) for word in words
    ):
        raise ValueError("Shell args must be a list of strings")
    args["args"] = cast("list[str]", list(words))
    if cwd is not None and (not isinstance(cwd, str) or not cwd.strip() or "\0" in cwd):
        raise ValueError("Shell cwd must be a nonblank path string without NUL")
    if env is not None and (
        not isinstance(env, Mapping)
        or any(
            not isinstance(name, str)
            or (value is not None and not isinstance(value, str))
            for name, value in env.items()
        )
    ):
        raise ValueError("Shell env must map string names to strings or None")
    paths = args["allow_read_write"]
    if isinstance(paths, Sequence) and not isinstance(paths, (str, bytes, bytearray)):
        paths = list(paths)
    validate(
        "gateway",
        "sdk_shell_request",
        {
            "command": args["command"],
            "id": args["id"],
            "allow_read_write": paths,
        },
    )


def _validate_input(args: Args) -> None:
    validate(
        "gateway",
        "sdk_shell_input",
        {key: args[key] for key in ("text", "is_enter", "is_last")},
    )


_Record: TypeAlias = "SdkShell"

if TYPE_CHECKING:
    _Base: TypeAlias = Entity[_Record]
else:
    # The small runtime cannot subscript a class of its own.
    _Base = Entity


class Shell(_Base):
    """A process that starts when you make the Shell handle."""

    @operation("Shell", kind="constructor", validate=_validate_start)
    def __init__(
        self,
        command: str,
        *,
        is_jailed: bool = False,
        cwd: str | None = None,
        env: Mapping[str, str | None] | None = None,
        stdin: str | bytes | None = None,
        is_tty: bool = False,
        is_stdin_open: bool = False,
        args: Sequence[str] = (),
        timeout: float | None = None,
        id: str | None = None,
        allow_read_write: Sequence[str] = (),
        session: _vis.Session | None = None,
    ) -> None:
        """Start the command and keep its process handle.

        ``stdin`` is text or bytes for the command; without a terminal, stdin ends
        after them unless ``is_stdin_open=True``. ``is_tty=True`` runs the
        command on a real terminal. ``type`` writes to either open input. ``args`` are words after the command, as ``"$@"``.
        Use ``id`` to name a process for later attachment in the same session.
        Only a jailed extension call can add paths under its session scratch
        directory or its declared writable grants with ``allow_read_write``.
        """
        ...

    @property
    def command(self) -> str | None:
        """The command of this process."""
        return self._data.get("command")

    @property
    def cwd(self) -> str | None:
        """The working directory of this process."""
        return self._data.get("cwd")

    @property
    def pid(self) -> int | None:
        """The process ID, if available."""
        return self._data.get("pid")

    @property
    @_stream
    def stdout(self) -> str:
        """The whole text of standard output so far, also while the process runs.

        A terminal has one stream, so all its text is here.
        """
        ...

    @property
    @_stream
    def stderr(self) -> str:
        """The whole text of standard error so far, also while the process runs."""
        ...

    @classmethod
    @operation(
        "Shell.attach",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Shell, raw),
    )
    def attach(cls, id: str, *, is_jailed: bool = False) -> Shell:
        """Get a handle to a Shell process by its handle ID or its start name."""
        ...

    @classmethod
    @operation("Shell.list", kind="classmethod", result=_shell_list)
    def list(cls, session: _vis.Session | None = None) -> builtins.list[Shell]:
        """List the Shell handles of the session."""
        ...

    @operation("Shell.poll", kind="method", result=_shell_result)
    def poll(self) -> ShellResult | None:
        """Return the result if the process stopped, or None if it still runs."""
        ...

    @operation("Shell.wait", kind="method", result=_shell_result)
    def wait(self, timeout: float | None = None) -> ShellResult:
        """Wait for the process to stop. The result has the whole text of both streams."""
        ...

    @operation("Shell.type", kind="method", validate=_validate_input)
    def type(
        self, text: str, *, is_enter: bool = True, is_last: bool = False
    ) -> ShellStatus:
        """Send text, adding a newline by default.

        ``is_last=True`` closes piped stdin after the write; empty text only
        closes it. A terminal ignores ``is_last``.
        """
        ...

    @operation("Shell.stop", kind="method")
    def stop(self) -> ShellStatus:
        """Stop the process and return the status."""
        ...

    def _async_await(self) -> Generator[object, None, ShellResult]:
        """Wait for the async process to stop and return its result."""
        return cast("Awaitable[ShellResult]", self.wait()).__await__()
