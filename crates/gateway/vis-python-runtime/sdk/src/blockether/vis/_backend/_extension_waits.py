"""Wait for a call-owned input receipt without blocking the async handler."""

from __future__ import annotations

import asyncio
from collections.abc import Callable, Iterator, Mapping
from contextlib import contextmanager, suppress
from typing import TYPE_CHECKING, TypedDict, cast

if TYPE_CHECKING:
    from blockether.vis._entities.view import _Validators

Invoke = Callable[[str, object], object]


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
) -> Iterator[Callable[[int], object]]:
    from blockether.vis import errors
    from blockether.vis._entities.view import _verdict

    service = "input-cancel"
    opening: dict[str, object] = {"op": "open", "request": request}
    if validators:
        opening["validators"] = {key: len(checks) for key, checks in validators.items()}
    receipt = cast(_Receipt, invoke(service, opening))["id"]

    def poll(wait_ms: int) -> object:
        answer = invoke(service, {"op": "poll", "id": receipt, "wait_ms": wait_ms})
        if not isinstance(answer, Mapping) or "validation" not in answer:
            return answer
        validation = cast(_Validation, answer["validation"])
        checks = (validators or {}).get(validation["field"], ())
        index = validation["index"]
        if type(index) is not int or not 0 <= index < len(checks):
            raise errors.ProtocolError("The host requested an unknown input validator")
        verdict = _verdict(checks[index], validation["value"], validation["values"])
        invoke(
            service,
            {
                "op": "validate",
                "id": receipt,
                "validation_id": validation["id"],
                "verdict": None if verdict is None else verdict[:2048],
            },
        )
        return None

    try:
        yield poll
    except (Exception, KeyboardInterrupt, asyncio.CancelledError):
        with suppress(Exception):
            invoke(service, {"op": "cancel", "id": receipt})
        raise


def input_answer(
    invoke: Invoke, request: object, validators: _Validators | None = None
) -> object:
    with _input_receipt(invoke, request, validators) as poll:
        while (answer := poll(1000)) is None:
            pass
        return answer


async def ainput(
    invoke: Invoke, request: object, validators: _Validators | None = None
) -> object:
    with _input_receipt(invoke, request, validators) as poll:
        while (answer := poll(0)) is None:
            await asyncio.sleep(0.05)
        return answer
