"""Wait for a call-owned input receipt. An async handler goes on meanwhile."""

from __future__ import annotations

import asyncio
from collections.abc import Awaitable, Callable, Iterator, Mapping
from contextlib import contextmanager, suppress
from typing import TYPE_CHECKING, TypedDict, cast

from blockether.vis._backend import WAIT_MS

if TYPE_CHECKING:
    from blockether.vis._entities.view import _Validators

Invoke = Callable[[str, object], object]
Wait = Callable[[str, object], Awaitable[object]]
_SERVICE = "input-cancel"


class _Receipt(TypedDict):
    id: str


class _Validation(TypedDict):
    """One value that the validators of the caller judge."""

    id: str
    field: str
    index: int
    value: object
    values: Mapping[str, object]


@contextmanager
def _input_receipt(
    invoke: Invoke,
    request: object,
    validators: _Validators | None,
) -> Iterator[tuple[Mapping[str, object], Callable[[object], object]]]:
    """Open the request. Give the poll and the function that reads its answer."""
    from blockether.vis import errors
    from blockether.vis._entities.view import _verdict

    opening: dict[str, object] = {"op": "open", "request": request}
    if validators:
        opening["validators"] = {key: len(checks) for key, checks in validators.items()}
    receipt = cast(_Receipt, invoke(_SERVICE, opening))["id"]

    def read(answer: object) -> object:
        if not isinstance(answer, Mapping) or "validation" not in answer:
            return answer
        validation = cast(_Validation, answer["validation"])
        checks = (validators or {}).get(validation["field"], ())
        index = validation["index"]
        if type(index) is not int or not 0 <= index < len(checks):
            raise errors.ProtocolError("The host requested an unknown input validator")
        verdict = _verdict(checks[index], validation["value"], validation["values"])
        invoke(
            _SERVICE,
            {
                "op": "validate",
                "id": receipt,
                "validation_id": validation["id"],
                "verdict": None if verdict is None else verdict[:2048],
            },
        )
        return None

    try:
        yield {"op": "poll", "id": receipt, "wait_ms": WAIT_MS}, read
    except (Exception, KeyboardInterrupt, asyncio.CancelledError):
        with suppress(Exception):
            invoke(_SERVICE, {"op": "cancel", "id": receipt})
        raise


def input_answer(
    invoke: Invoke, request: object, validators: _Validators | None = None
) -> object:
    with _input_receipt(invoke, request, validators) as (poll, read):
        while (answer := read(invoke(_SERVICE, poll))) is None:
            pass
        return answer


async def ainput(
    invoke: Invoke, wait: Wait, request: object, validators: _Validators | None = None
) -> object:
    with _input_receipt(invoke, request, validators) as (poll, read):
        while (answer := read(await wait(_SERVICE, poll))) is None:
            pass
        return answer
