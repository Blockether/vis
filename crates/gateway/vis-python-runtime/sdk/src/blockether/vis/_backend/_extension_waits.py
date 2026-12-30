"""Wait for a call-owned input receipt. An async handler goes on meanwhile."""

from __future__ import annotations

import asyncio
from collections.abc import Awaitable, Callable, Iterator, Mapping
from contextlib import contextmanager, suppress
from typing import TYPE_CHECKING, TypeAlias, cast

from blockether.vis._backend import WAIT_MS

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._entities.view import _Validators

    HostService: TypeAlias = _types.ExtensionHostHostService
    Invoke: TypeAlias = Callable[[HostService, object], object]
    Wait: TypeAlias = Callable[[HostService, object], Awaitable[object]]

_SERVICE: HostService = "input-cancel"


@contextmanager
def _input_receipt(
    invoke: Invoke,
    request: _types.SdkInputRequest,
    validators: _Validators | None,
) -> Iterator[
    tuple[_types.ExtensionHostInputCancelServicePayloadPoll, Callable[[object], object]]
]:
    """Open the request. Give the poll and the function that reads its answer."""
    from blockether.vis import errors
    from blockether.vis._entities.view import _verdict

    opening: _types.ExtensionHostInputCancelServicePayloadOpen = {
        "op": "open",
        "request": request,
    }
    if validators:
        opening["validators"] = {key: len(checks) for key, checks in validators.items()}
    opened = invoke(_SERVICE, opening)
    receipt = cast("_types.ExtensionHostInputCancelServiceResultId", opened)["id"]

    def read(answer: object) -> object:
        if not isinstance(answer, Mapping) or "validation" not in answer:
            return answer
        asked = cast("_types.ExtensionHostInputCancelServiceResultValidation", answer)
        validation = asked["validation"]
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
    invoke: Invoke,
    request: _types.SdkInputRequest,
    validators: _Validators | None = None,
) -> object:
    with _input_receipt(invoke, request, validators) as (poll, read):
        while (answer := read(invoke(_SERVICE, poll))) is None:
            pass
        return answer


async def ainput(
    invoke: Invoke,
    wait: Wait,
    request: _types.SdkInputRequest,
    validators: _Validators | None = None,
) -> object:
    with _input_receipt(invoke, request, validators) as (poll, read):
        while (answer := read(await wait(_SERVICE, poll))) is None:
            pass
        return answer
