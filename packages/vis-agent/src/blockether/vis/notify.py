"""Show notices in Vis."""

from __future__ import annotations

from blockether.vis._ops import operation

__all__ = ["info", "success", "warn", "error"]


@operation("notify.info")
def info(
    text: object,
    *,
    title: str | None = None,
    duration_ms: int | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `info`."""
    ...


@operation("notify.success")
def success(
    text: object,
    *,
    title: str | None = None,
    duration_ms: int | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `success`."""
    ...


@operation("notify.warn")
def warn(
    text: object,
    *,
    title: str | None = None,
    duration_ms: int | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `warn`."""
    ...


@operation("notify.error")
def error(
    text: object,
    *,
    title: str | None = None,
    duration_ms: int | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show a notice with level `error`."""
    ...
