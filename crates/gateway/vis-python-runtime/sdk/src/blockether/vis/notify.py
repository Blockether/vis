"""Show notices in Vis."""

from __future__ import annotations

import math
from typing import Any

from blockether.vis._ops import operation

__all__ = ["info", "success", "warn", "error"]


def _duration(args: dict[str, Any]) -> None:
    """Turn `duration` in seconds into the `duration_ms` that the gateway takes."""
    seconds = args.pop("duration", None)
    args["duration_ms"] = None
    if seconds is None:
        return
    from blockether.vis._contracts import definition

    rule = definition("gateway", "notification_payload")["properties"]["duration_ms"]
    low, high = rule["minimum"] / 1000, rule["maximum"] / 1000
    if (
        type(seconds) not in (int, float)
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
