"""Publish tool presentations through the current callback binding."""

from __future__ import annotations

import inspect
from collections.abc import Callable
from functools import wraps
from typing import TYPE_CHECKING, cast

from blockether.vis._wire import Keywords

from . import _binding
from .activity import Activity, ActivityPresentation

if TYPE_CHECKING:
    from ._backend import Args
    from ._types_generated import ActivityDeclaration, ActivityPresenter


def activity_spec(activity: Activity | None) -> ActivityDeclaration | None:
    if activity is None:
        return None
    if not isinstance(activity, Activity):
        raise TypeError("activity must be a vis.Activity declaration")
    spec: ActivityDeclaration = {
        "presenter": cast("ActivityPresenter", activity.presenter),
        "show_start": activity.show_start,
    }
    if activity.label is not None:
        spec["label"] = activity.label
    return spec


def activity_call(
    fn: Callable[..., object], activity: Activity | None
) -> Callable[..., object]:
    activity_spec(activity)
    if activity is None or activity.render is None:
        return fn
    renderer = activity.render

    def render(
        phase: str,
        args: tuple[object, ...],
        kwargs: Keywords,
        result: object,
        error: BaseException | None,
    ) -> ActivityPresentation | None:
        presentation = renderer(
            phase=phase, args=args, kwargs=kwargs, result=result, error=error
        )
        return presentation if isinstance(presentation, ActivityPresentation) else None

    def publish(
        phase: str,
        args: tuple[object, ...],
        kwargs: Keywords,
        result: object = None,
        error: BaseException | None = None,
    ) -> None:
        try:
            binding = _binding.current.get()
            presentation = render(phase, args, kwargs, result, error)
            if (
                presentation is not None
                and binding is not None
                and binding.call is not None
            ):
                binding.backend.call(
                    "activity.publish",
                    cast("Args", {"activity": presentation}),
                    binding,
                )
        except Exception:
            pass  # Presentation must not change the tool result.

    async def apublish(
        phase: str,
        args: tuple[object, ...],
        kwargs: Keywords,
        result: object = None,
        error: BaseException | None = None,
    ) -> None:
        try:
            binding = _binding.current.get()
            presentation = render(phase, args, kwargs, result, error)
            if (
                presentation is not None
                and binding is not None
                and binding.call is not None
            ):
                payload = cast("Args", {"activity": presentation})
                if binding.flavor == "sync":
                    binding.backend.call("activity.publish", payload, binding)
                else:
                    await binding.backend.acall("activity.publish", payload, binding)
        except Exception:
            pass  # Presentation must not change the tool result.

    @wraps(fn)
    async def ainvoke(*args: object, **kwargs: object) -> object:
        if activity.show_start:
            await apublish("start", args, kwargs)
        try:
            result = fn(*args, **kwargs)
            if inspect.isawaitable(result):
                result = await result
        except BaseException as error:
            await apublish("failure", args, kwargs, error=error)
            raise
        await apublish("success", args, kwargs, result=result)
        return result

    if inspect.iscoroutinefunction(fn):
        return ainvoke

    @wraps(fn)
    def invoke(*args: object, **kwargs: object) -> object:
        if activity.show_start:
            publish("start", args, kwargs)
        try:
            result = fn(*args, **kwargs)
        except BaseException as error:
            publish("failure", args, kwargs, error=error)
            raise
        publish("success", args, kwargs, result=result)
        return result

    invoke.__vis_async_activity__ = ainvoke  # type: ignore[attr-defined]
    return invoke
