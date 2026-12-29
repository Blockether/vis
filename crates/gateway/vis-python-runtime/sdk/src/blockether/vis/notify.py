"""Show notices in Vis."""

from __future__ import annotations

import math
from typing import TYPE_CHECKING, cast

from blockether.vis._ops import operation
from blockether.vis._wire import OpenObject

if TYPE_CHECKING:
    from blockether.vis._backend import Args

__all__ = ["info", "success", "warn", "error"]


def _duration(args: Args) -> None:
    """Turn `duration` in seconds into the `duration_ms` that the gateway takes."""
    # The gateway has no `duration`, so the key does not stay in the arguments.
    seconds = cast("OpenObject", args).pop("duration", None)
    args["duration_ms"] = None
    if seconds is None:
        return
    from blockether.vis._contracts import definition

    rule = definition("gateway", "notification_payload")["properties"]["duration_ms"]
    low, high = rule["minimum"] / 1000, rule["maximum"] / 1000
    if (
        (type(seconds) is not int and type(seconds) is not float)
        or not math.isfinite(seconds)
        or not low <= seconds <= high
    ):
        raise ValueError(f"duration must be seconds from {low:g} to {high:g}")
    args["duration_ms"] = math.ceil(seconds * 1000)


@operation("notify.info", validate=_duration)
def info(
    text: object,
    *,
    title: str | None = None,
    duration: float | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `info`."""
    ...


@operation("notify.success", validate=_duration)
def success(
    text: object,
    *,
    title: str | None = None,
    duration: float | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `success`."""
    ...


@operation("notify.warn", validate=_duration)
def warn(
    text: object,
    *,
    title: str | None = None,
    duration: float | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `warn`."""
    ...


@operation("notify.error", validate=_duration)
def error(
    text: object,
    *,
    title: str | None = None,
    duration: float | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `error`."""
    ...
