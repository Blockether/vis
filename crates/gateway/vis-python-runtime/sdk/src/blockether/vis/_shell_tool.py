"""Adapt a managed runtime Shell tool descriptor to its task handle."""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from typing import Any, Literal, NotRequired, Protocol, Self, TypedDict, cast, overload

from ._shell_result import ShellLogOptions, ShellLogs, ShellResult
from ._task_door import _observe_door
from ._task_future import HostFuture
from ._wire import JSONValue, _DoorRequest

_ShellBatch = Sequence[_DoorRequest]


class _LocalShellDescriptor(TypedDict):
    token: object
    snapshot: Mapping[str, JSONValue]


class _ShellDone(TypedDict):
    state: Literal["done"]
    value: Mapping[str, JSONValue]
    snapshot: NotRequired[Mapping[str, JSONValue]]


class _ShellPending(TypedDict):
    state: Literal["running", "cancelled", "failed", "missing", "abandoned"]
    snapshot: NotRequired[Mapping[str, JSONValue]]
    error: NotRequired[str | Exception]
    message: NotRequired[str]


_ShellOutcome = _ShellDone | _ShellPending
_ShellSettlement = (
    tuple[Literal["running", "cancelled"], None]
    | tuple[Literal["done"], "ShellResult"]
    | tuple[Literal["failed"], Exception]
)


class _ShellTaskCall(Protocol):
    @overload
    def __call__(
        self, token: None, op: Literal["await_batch"], options: _ShellBatch, /
    ) -> list[_ShellOutcome]: ...
    @overload
    def __call__(
        self,
        token: object,
        op: Literal["await"],
        options: Mapping[str, JSONValue],
        /,
    ) -> _ShellOutcome: ...
    @overload
    def __call__(
        self,
        token: object,
        op: Literal["cancel"],
        options: Mapping[str, JSONValue],
        /,
    ) -> bool: ...
    @overload
    def __call__(
        self,
        token: object,
        op: Literal["snapshot", "send", "logs"],
        options: Mapping[str, JSONValue],
        /,
    ) -> Mapping[str, JSONValue]: ...


class _ToolShellTask(HostFuture[ShellResult]):
    """The Future for a shell process owned by the host."""

    _kind: Literal["shell"] = "shell"

    def __init__(
        self,
        descriptor: _LocalShellDescriptor,
        call: _ShellTaskCall,
        *,
        is_tool: bool = False,
    ) -> None:
        super().__init__()
        self._vis_is_tool = is_tool
        self._vis_call = call
        self._vis_token = descriptor["token"]
        self._vis_cancel_on_await = not descriptor["snapshot"].get(
            "already_running", False
        )
        snapshot = descriptor["snapshot"]
        if snapshot.get("status") == "running":
            snapshot = {
                key: value
                for key, value in snapshot.items()
                if key not in {"timed_out", "timeout_secs"}
            }
        self._vis_snapshot = self._result_from(snapshot)
        try:
            _observe_door(call, self._batch, self, (self._vis_token, {"read": True}))
        except RuntimeError:
            self.cancel()
            raise

    @overload
    def _op(self, op: Literal["await"], **options: JSONValue) -> _ShellOutcome: ...
    @overload
    def _op(self, op: Literal["cancel"], **options: JSONValue) -> bool: ...
    @overload
    def _op(
        self, op: Literal["snapshot", "send", "logs"], **options: JSONValue
    ) -> Mapping[str, JSONValue]: ...

    def _op(
        self,
        op: Literal["await", "cancel", "snapshot", "send", "logs"],
        **options: JSONValue,
    ) -> _ShellOutcome | Mapping[str, JSONValue] | bool:
        return self._vis_call(self._vis_token, op, options)

    def _result_from(self, value: Mapping[str, JSONValue]) -> ShellResult:
        if self._vis_is_tool:
            value = {"op": "shell", **value}
        return ShellResult(value, self._read_logs)

    def _read_logs(self, spec: ShellLogOptions) -> Mapping[str, JSONValue]:
        return self._op("logs", **cast("Mapping[str, JSONValue]", spec))

    @property
    def logs(self) -> ShellLogs:
        """Return the log reader of the process."""
        return self._vis_snapshot.logs

    def type(self, text: str, is_enter: bool = True, *, is_last: bool = False) -> Self:
        """Send `text` to open stdin or to a terminal. Return this future.

        With `is_enter=True`, the default, Enter follows the text.
        `is_last=True` closes piped stdin after the write.
        """
        if not isinstance(text, str):
            raise TypeError("bash `text` must be a string.")
        if not isinstance(is_enter, bool):
            raise TypeError("bash `is_enter` must be a bool.")
        if not isinstance(is_last, bool):
            raise TypeError("bash `is_last` must be a bool.")
        self._op(
            "send",
            text=text,
            is_enter=is_enter,
            **({"is_last": True} if is_last else {}),
        )
        return self

    def _read_snapshot(self) -> ShellResult:
        if self.done() and not self.cancelled() and self.exception() is None:
            return self.result()
        return self._vis_snapshot

    def snapshot(self) -> ShellResult:
        """Read the current process state without waiting for it to exit."""
        if self.done():
            return self._read_snapshot()
        value = self._op("snapshot")
        if self._vis_snapshot.get("already_running") and value["status"] == "running":
            value = {**value, "already_running": True}
        return self._result_from(value)

    def __getitem__(self, key: str) -> Any:
        """Return a field of the most recent result that the future received. Raise KeyError when it is absent.

        Use `snapshot()` to read the current process state.
        """
        return self._read_snapshot()[key]

    def get(self, key: str, default: object = None) -> Any:
        """Return a field of the most recent result that the future received, or `default` when it is absent.

        Use `snapshot()` to read the current process state.
        """
        return self._read_snapshot().get(key, default)

    def __getattr__(self, name: str) -> Any:
        if name == "wait":
            raise AttributeError(
                "Use await asyncio.wait([task], timeout=seconds), "
                "or concurrent.futures.wait([task], timeout=seconds) in a plain def. "
                "Then read the fields on task."
            )
        if name.startswith("_"):
            raise AttributeError(name)
        return getattr(self._read_snapshot(), name)

    def running(self) -> bool:
        """Return True until the future completes."""
        return not self.done()

    def cancel(self, msg: object = None) -> bool:
        """Ask the host to stop the process. Return True when the host accepts the request.

        Return False when the future is done or the host refuses the request.
        """
        if self.done():
            return False
        return bool(self._op("cancel"))

    def _batch(self, requests: _ShellBatch) -> list[_ShellOutcome]:
        return self._vis_call(None, "await_batch", requests)

    def _decode_outcome(self, answer: _ShellOutcome) -> _ShellSettlement:
        state = answer["state"]
        if state == "running":
            return state, None
        if "snapshot" in answer:
            self._vis_snapshot = self._result_from(answer["snapshot"])
        if answer["state"] == "done":
            return answer["state"], self._result_from(answer["value"])
        if state == "cancelled":
            return state, None
        message = answer.get("error") or answer.get("message")
        return "failed", (
            message
            if isinstance(message, Exception)
            else RuntimeError(message or f"Shell Task is {state}.")
        )

    def _settlement(
        self,
    ) -> _ShellSettlement:
        return self._decode_outcome(self._op("await", timeout_ms=0))

    def _settle_cancelled(self) -> None:
        super().cancel()

    def _observe_outcome(self, answer: _ShellOutcome) -> None:
        try:
            outcome = self._decode_outcome(answer)
        except Exception as error:
            self.set_exception(error)
        else:
            if outcome[0] == "done":
                self.set_result(outcome[1])
            elif outcome[0] == "cancelled":
                self._settle_cancelled()
            elif outcome[0] == "failed":
                self.set_exception(outcome[1])


def shell_tool_result(
    descriptor: _LocalShellDescriptor, call: object, *, is_tool: bool = True
) -> _ToolShellTask:
    """Bind the exact process capability in a shell tool reply."""
    if "token" not in descriptor or "snapshot" not in descriptor:
        raise RuntimeError("Shell start did not return a process task.")
    return _ToolShellTask(descriptor, cast("_ShellTaskCall", call), is_tool=is_tool)
