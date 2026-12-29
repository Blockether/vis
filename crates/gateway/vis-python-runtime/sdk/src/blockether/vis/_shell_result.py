"""The result of a Shell process."""

from __future__ import annotations

from typing import Literal, Never

from ._vis_records import shape_text
from ._wire import JSONValue


class ShellResult(dict[str, JSONValue]):
    """The end of a process: its exit, and the whole text of `stdout` and `stderr`.

    Each field is a key and an attribute.
    """

    id: str
    name: str
    session_id: str
    shell: Literal["bash", "pwsh"]
    command: str | None
    cwd: str | None
    pid: int | None
    exit: int | None
    status: str
    stdout: str
    stderr: str
    timed_out: bool
    timeout_ms: int | None

    def __missing__(self, key: object) -> Never:
        raise KeyError(f"{key!r} is not a key of a Shell result. {shape_text(self)}")

    def __getattr__(self, name: str) -> JSONValue:
        # A private name is not a field: copy and pickle look for such names.
        if name in self and not name.startswith("_"):
            return self[name]
        raise AttributeError(
            f"A Shell result has no attribute {name!r}. {shape_text(self)}",
            name=name,
            obj=self,
        )
