"""Shell processes that belong to a Vis session."""

from __future__ import annotations

import builtins
from collections.abc import Generator, Mapping, Sequence
from typing import Any, TypedDict, cast

import blockether.vis as _vis
from blockether.vis._contracts import validate
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._shell_result import AsyncShellResult, ShellResult
from blockether.vis._types_generated import ShellLogPage


class ShellStatus(TypedDict, total=False):
    """The status of one shell process."""

    id: str
    status: str
    out: str


def _shell_result(raw: Any, maker: Maker) -> ShellResult | None:
    if raw is None or isinstance(raw, ShellResult):
        return raw

    shell = maker.make(Shell, raw)
    if maker.flavor == "async":
        return AsyncShellResult(raw, shell.logs)

    def read_logs(options: Mapping[str, int]) -> Mapping[str, Any]:
        return cast(
            Mapping[str, Any],
            shell.logs(
                options.get("offset"),
                lines=options.get("lines"),
                limit=options.get("limit"),
            ),
        )

    return ShellResult(raw, read_logs)


def _shell_list(raw: list | dict, maker: Maker) -> list[Shell]:
    return maker.many(Shell, raw["shells"] if isinstance(raw, dict) else raw)


def _validate_start(args: dict[str, Any]) -> None:
    stdin, cwd, env = args["stdin"], args["cwd"], args["env"]
    if stdin is not None and stdin not in ("tty", "null"):
        raise ValueError("Shell stdin must be 'tty', 'null' or None")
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


def _validate_logs(args: dict[str, Any]) -> None:
    for name in ("offset", "lines", "limit"):
        value = args[name]
        if value is not None and (
            type(value) is not int or not -(2**63) <= value < 2**63
        ):
            raise ValueError(f"Shell log {name} must be a whole 64-bit integer")
    if args["limit"] is not None and args["limit"] < 0:
        raise ValueError("Shell log limit must not be negative")


class Shell(Entity):
    """A process that starts when you make the shell handle."""

    @operation("Shell", kind="constructor", validate=_validate_start)
    def __init__(
        self,
        command: str,
        *,
        is_jailed: bool = False,
        cwd: str | None = None,
        env: Mapping[str, str | None] | None = None,
        stdin: str | None = None,
        timeout: float | None = None,
        id: str | None = None,
        allow_read_write: Sequence[str] = (),
        session: _vis.Session | None = None,
    ) -> None:
        """Start the command and keep its process handle.

        Use ``id`` to name a shell for later attachment in the same session.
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

    @classmethod
    @operation(
        "Shell.attach",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Shell, raw),
    )
    def attach(cls, id: str, *, is_jailed: bool = False) -> Shell:
        """Get a handle to a shell by its handle ID or its start name."""
        ...

    @classmethod
    @operation("Shell.list", kind="classmethod", result=_shell_list)
    def list(cls, session: _vis.Session | None = None) -> builtins.list[Shell]:
        """List the shell handles of the session."""
        ...

    @operation("Shell.poll", kind="method", result=_shell_result)
    def poll(self) -> ShellResult | None:
        """Return the result if the process stopped, or None if it still runs."""
        ...

    @operation("Shell.wait", kind="method", result=_shell_result)
    def wait(self, timeout: float | None = None) -> ShellResult:
        """Wait for the process to stop and return its result."""
        ...

    @operation("Shell.logs", kind="method", validate=_validate_logs)
    def logs(
        self,
        offset: int | None = None,
        *,
        lines: int | None = None,
        limit: int | None = None,
    ) -> ShellLogPage:
        """Read a byte and line window. A negative offset reads from the end."""
        ...

    @operation("Shell.type", kind="method")
    def type(self, text: str) -> ShellStatus:
        """Send text to the process."""
        ...

    @operation("Shell.stop", kind="method")
    def stop(self) -> ShellStatus:
        """Stop the process and return the status."""
        ...

    def _async_await(self) -> Generator[Any, None, ShellResult]:
        """Wait for the async process to stop and return its result."""
        return self.wait().__await__()
