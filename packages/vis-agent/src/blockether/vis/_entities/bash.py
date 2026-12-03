"""Bash processes that belong to a Vis session."""

from __future__ import annotations

import builtins
from collections.abc import Generator, Mapping, Sequence
from typing import Any, Literal, TypedDict, cast

import blockether.vis as _vis
from blockether.vis._contracts import validate
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._shell_result import AsyncBashResult, BashResult, _log_page_count
from blockether.vis._types_generated import BashLogPage


class BashStatus(TypedDict, total=False):
    """The status of one Bash process."""

    id: str
    status: str
    out: str


def _shell_result(raw: Any, maker: Maker) -> BashResult | None:
    if raw is None or isinstance(raw, BashResult):
        return raw

    shell = maker.make(Bash, raw)
    if maker.flavor == "async":
        return AsyncBashResult(raw, shell.logs)

    def read_logs(options: Mapping[str, int | None]) -> Mapping[str, Any]:
        count: int | Literal["all"] | None = options.get("max_pages")
        if count is None and "max_pages" in options:
            count = "all"
        return cast(
            Mapping[str, Any],
            shell.logs(
                options.get("offset"),
                lines=options.get("lines"),
                limit=options.get("limit"),
                max_pages=count,
            ),
        )

    return BashResult(raw, read_logs)


def _shell_list(raw: list | dict, maker: Maker) -> list[Bash]:
    return maker.many(Bash, raw["bash"] if isinstance(raw, dict) else raw)


def _validate_start(args: dict[str, Any]) -> None:
    stdin, cwd, env = args["stdin"], args["cwd"], args["env"]
    if stdin is not None and stdin not in ("tty", "null"):
        raise ValueError("Bash stdin must be 'tty', 'null' or None")
    if cwd is not None and (not isinstance(cwd, str) or not cwd.strip() or "\0" in cwd):
        raise ValueError("Bash cwd must be a nonblank path string without NUL")
    if env is not None and (
        not isinstance(env, Mapping)
        or any(
            not isinstance(name, str)
            or (value is not None and not isinstance(value, str))
            for name, value in env.items()
        )
    ):
        raise ValueError("Bash env must map string names to strings or None")
    paths = args["allow_read_write"]
    if isinstance(paths, Sequence) and not isinstance(paths, (str, bytes, bytearray)):
        paths = list(paths)
    validate(
        "gateway",
        "sdk_bash_request",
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
            raise ValueError(f"Bash log {name} must be a whole 64-bit integer")
    if args["limit"] is not None and args["limit"] < 0:
        raise ValueError("Bash log limit must not be negative")
    if args["max_pages"] != "all":
        _log_page_count(args["max_pages"])


class Bash(Entity):
    """A process that starts when you make the Bash handle."""

    @operation("Bash", kind="constructor", validate=_validate_start)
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

    @classmethod
    @operation(
        "Bash.attach",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Bash, raw),
    )
    def attach(cls, id: str, *, is_jailed: bool = False) -> Bash:
        """Get a handle to a Bash process by its handle ID or its start name."""
        ...

    @classmethod
    @operation("Bash.list", kind="classmethod", result=_shell_list)
    def list(cls, session: _vis.Session | None = None) -> builtins.list[Bash]:
        """List the Bash handles of the session."""
        ...

    @operation("Bash.poll", kind="method", result=_shell_result)
    def poll(self) -> BashResult | None:
        """Return the result if the process stopped, or None if it still runs."""
        ...

    @operation("Bash.wait", kind="method", result=_shell_result)
    def wait(self, timeout: float | None = None) -> BashResult:
        """Wait for the process to stop and return its result."""
        ...

    @operation("Bash.logs", kind="method", validate=_validate_logs)
    def logs(
        self,
        offset: int | None = None,
        *,
        lines: int | None = None,
        limit: int | None = None,
        max_pages: int | Literal["all"] | None = None,
    ) -> BashLogPage:
        """Read a byte and line window. A negative offset reads from the end.

        Give a positive page count or ``"all"`` to get the window text in one call.
        The offsets and end flag then describe the last page.
        """
        ...

    @operation("Bash.type", kind="method")
    def type(self, text: str) -> BashStatus:
        """Send text to the process."""
        ...

    @operation("Bash.stop", kind="method")
    def stop(self) -> BashStatus:
        """Stop the process and return the status."""
        ...

    def _async_await(self) -> Generator[Any, None, BashResult]:
        """Wait for the async process to stop and return its result."""
        return self.wait().__await__()
