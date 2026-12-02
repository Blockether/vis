"""Shell log records and their paged text access."""

from __future__ import annotations

from collections.abc import Awaitable, Callable, Iterable, Iterator, Mapping
from types import NotImplementedType
from typing import Any, Never, cast

from ._types_generated import ShellLogPage
from ._wire import JSONValue

# The words of a log read that mean another word. The engine reads the same words.
_SHELL_LOG_ALIASES = {
    "n": "lines",
    "tail": "lines",
    "start": "offset",
    "bytes": "limit",
}
_SHELL_LOG_PAGE_CAP = 10
# Other attribute names of a field. A terminal joins stderr to stdout, so `out` holds both.
_SHELL_FIELD_ALIASES = {"err": "out"}
# The text reads that a log page answers from its `out` text.
_SHELL_LOG_TEXT_READS = frozenset(
    (
        "count",
        "endswith",
        "find",
        "index",
        "lower",
        "lstrip",
        "partition",
        "removeprefix",
        "removesuffix",
        "replace",
        "rfind",
        "rindex",
        "rpartition",
        "rsplit",
        "rstrip",
        "split",
        "splitlines",
        "startswith",
        "strip",
        "upper",
    )
)


def _shell_field_notes(keys: Iterable[object], empty: str) -> str:
    # Each key with its short meaning from the shell-result schema.
    try:
        from ._contracts import definition

        notes = definition("shell-result", "shell_result")["properties"]
    except (ImportError, OSError, KeyError, ValueError):
        notes = {}
    lines = [
        f"\n  {key}: {notes[key]['description']}"
        if isinstance(notes.get(key), dict) and "description" in notes[key]
        else f"\n  {key}"
        for key in keys
    ]
    return "".join(lines) or empty


def _shell_attr_miss(keys: list[object], name: str) -> str:
    """The message for an attribute that is not a field of a shell result."""
    names = [key for key in keys if isinstance(key, str) and key.isidentifier()]
    dot = "exit" if "exit" in names else next(iter(names), "key")
    by_key = [key for key in names if hasattr(dict, key)]
    only_key = f" A dict method name reads only by key: r[{by_key[0]!r}]." if by_key else ""
    return (
        f"{name!r} is not a field of this shell result. Read a field as r.{dot} "
        f"or r[{dot!r}].{only_key}{_shell_name_tip(keys, name)} "
        f"Method: r.logs(offset, lines). Keys:{_shell_field_notes(keys, ' (none)')}"
    )


def _shell_name_tip(names: Iterable[object], wanted: str) -> str:
    # A near name contains the wrong name or is a part of it.
    low = wanted.lower()
    near = [
        name
        for name in names
        if isinstance(name, str) and (low in name.lower() or name.lower() in low)
    ]
    if not near:
        return ""
    return " Did you mean " + " / ".join(repr(name) for name in near) + "?"


class ShellLogs:
    """The log reader of a shell handle.

    A call reads one page. A text method, a key or a slice reads the current log.
    """

    __slots__ = ("_shell",)

    def __init__(self, shell: ShellResult) -> None:
        self._shell = shell

    def __call__(
        self,
        offset: int | None = None,
        lines: int | None = None,
        limit: int | None = None,
        **aliases: int | None,
    ) -> ShellResult:
        """Read one log page.

        Omit `offset` to read the end. Use `offset=0` to start at the beginning,
        a positive offset for a byte position, or a negative offset to read that
        number of lines from the end. `lines` sets the line window; a negative
        value reads toward the beginning. `limit` sets the byte limit.
        """
        return self._shell._vis_logs(offset, lines, limit, **aliases)

    def __getattr__(self, name: str) -> Callable[..., object]:
        if name in _SHELL_LOG_TEXT_READS:
            return getattr(self()["out"], name)
        raise AttributeError(
            f"'{type(self).__name__}' object has no attribute '{name}'"
        )

    def __getitem__(self, key: str | slice) -> Any:
        """Read one page from the end of the log. Return the named field, or a slice of the output text for a slice key."""
        return self()[key]


class ShellResult(dict[str, JSONValue]):
    """Shell fields and a log reader bound to the process that produced them."""

    _vis_logs_spec: dict[str, Any] | None = None

    def __init__(
        self,
        raw: Mapping[str, JSONValue],
        read_logs: Callable[[Mapping[str, int]], Mapping[str, JSONValue]],
    ) -> None:
        super().__init__(raw)
        self._vis_read_logs = read_logs

    def _vis_is_log_page(self) -> bool:
        return dict.get(self, "stage") == "logs"

    def _vis_keys_text(self, empty: str) -> str:
        return ", ".join(repr(key) for key in self) or empty

    def __missing__(self, key: object) -> Never:
        if not isinstance(key, str):
            raise KeyError(
                f"cannot index this shell result with {key!r}: a dict is not "
                "sliceable or positional — use list(d), d.items(), or a string key. "
                f"Keys: {self._vis_keys_text('(no keys)')}"
            )
        # The runtime handle names a result by its tool. Use the same names, so that
        # the two handles say the same words.
        stage = dict.get(self, "stage")
        tool = "shell" if stage in (None, "run", "background") else f"_shell_{stage}"
        raise KeyError(
            f"{key!r} is not a key of {tool!r} result. "
            f"Keys: {self._vis_keys_text('(no keys)')}.{_shell_name_tip(self, key)} "
            "Read the keys it returned instead of guessing another name; use "
            ".get(k, default) when the field is optional."
        )

    def __getitem__(self, key: str | slice) -> Any:
        """Return one field. On a log page, a slice reads the text of the page."""
        if isinstance(key, slice) and self._vis_is_log_page():
            return dict.__getitem__(self, "out")[key]
        return dict.__getitem__(self, key)

    def __getattr__(self, name: str) -> Any:
        # A private name is not a field: copy and pickle look for such names.
        if name.startswith("_"):
            raise AttributeError(name)
        if name in _SHELL_LOG_TEXT_READS and self._vis_is_log_page():
            out = dict.get(self, "out")
            if isinstance(out, str):
                return getattr(out, name)
        if name in self:
            return dict.__getitem__(self, name)
        alias = _SHELL_FIELD_ALIASES.get(name)
        if alias is not None and alias in self:
            return dict.__getitem__(self, alias)
        raise AttributeError(_shell_attr_miss(list(self), name))

    def _vis_log_text_concat(
        self, other: object, is_reversed: bool
    ) -> str | NotImplementedType:
        if not self._vis_is_log_page() or not isinstance(other, str):
            return NotImplemented
        out = dict.__getitem__(self, "out")
        return other + out if is_reversed else out + other

    def __add__(self, other: object) -> str | NotImplementedType:
        return self._vis_log_text_concat(other, False)

    def __radd__(self, other: object) -> str | NotImplementedType:
        return self._vis_log_text_concat(other, True)

    @property
    def logs(self) -> ShellLogs:
        """Return a callable that reads one page of the process log.

        Call it as `logs(offset=None, lines=None, limit=None)`;
        `ShellLogs.__call__` gives the rules.
        """
        return ShellLogs(self)

    def _vis_log_page(self, spec: Mapping[str, int]) -> ShellResult:
        page = ShellResult(self._vis_read_logs(spec), self._vis_read_logs)
        page._vis_logs_spec = dict(spec)
        return page

    def _vis_log_spec(self) -> dict[str, int]:
        spec = self._vis_logs_spec
        if spec is None:
            raise RuntimeError(
                "shell log paging starts on a log page; call "
                "sh.logs(0, lines=100) first."
            )
        return spec

    def _vis_logs(
        self,
        offset: int | None = None,
        lines: int | None = None,
        limit: int | None = None,
        **aliases: int | None,
    ) -> ShellResult:
        # A NEGATIVE offset reads the last n LINES; a positive one is a byte cursor.
        # `lines` is the line window: the last n lines without an offset, the next
        # n lines from an offset, and the n lines above the offset when negative.
        named = {"offset": offset, "lines": lines, "limit": limit}
        for key, value in aliases.items():
            canonical = _SHELL_LOG_ALIASES.get(key)
            if canonical is None:
                raise TypeError(
                    f"logs: no keyword '{key}'. Keywords: offset, lines, limit "
                    "(n/tail mean lines, start means offset)."
                )
            if named[canonical] is not None:
                raise TypeError(f"logs: {canonical} named twice, as '{key}' too.")
            named[canonical] = value
        return self._vis_log_page(
            {key: value for key, value in named.items() if value is not None}
        )

    def __next__(self) -> ShellResult:
        """Read the next page in the current paging direction. Start with a page from `logs()`.

        Raise StopIteration when paging cannot continue. On a result that is not
        a log page, raise RuntimeError.
        """
        spec = self._vis_log_spec()
        lines = spec.get("lines")
        if lines is not None and int(lines) < 0:
            cursor = cast("int | None", self.get("offset"))
            if cursor is None or int(cursor) <= 0 or cursor == spec.get("offset"):
                raise StopIteration
        else:
            if self.get("is_eof"):
                raise StopIteration
            cursor = cast("int | None", self.get("next_offset"))
            if cursor is None or cursor in (self.get("offset"), spec.get("offset")):
                raise StopIteration
        return self._vis_log_page(dict(spec, offset=int(cursor)))

    def pages(self, max_pages: int | None = None) -> Iterator[ShellResult]:
        """Yield this log page, then follow its paging direction.

        Yield this page even when `max_pages` is zero or negative. The default
        limit is 10 pages, with this page included. On a result that is not a
        log page, raise RuntimeError.
        """
        self._vis_log_spec()
        cap = _SHELL_LOG_PAGE_CAP if max_pages is None else int(max_pages)
        page = self
        seen = 0
        while page is not None:
            yield page
            seen += 1
            if seen >= cap:
                break
            page = next(page, None)


class AsyncShellResult(ShellResult):
    """Shell fields with an async reader for the process log."""

    def __init__(
        self,
        raw: Mapping[str, JSONValue],
        read_logs: Callable[..., Awaitable[ShellLogPage]],
    ) -> None:
        dict.__init__(self, raw)
        self._read_async_logs = read_logs

    async def logs(  # type: ignore[override]
        self,
        offset: int | None = None,
        *,
        lines: int | None = None,
        limit: int | None = None,
    ) -> ShellLogPage:
        """Read one page of the process log."""
        return await self._read_async_logs(offset, lines=lines, limit=limit)
