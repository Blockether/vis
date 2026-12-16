"""Vis entrypoint. The business logic lives in vis_greeter, not in this file."""

from blockether.vis import Extension, activity
from vis_greeter import Greeter


def greeting_activity(*, phase, result, **_):
    """Show the greeting and its character count, not the result object's repr."""
    if phase != "success":
        return None
    return activity.ActivityPresentation(
        "Greet person",
        f"{result.characters} characters",
        (activity.ActivityText(result.text[:1000]),),
    )


ext = Extension(
    name="vis-greeter",
    description="Typed greeting tools and an optional greeting procedure.",
    alias="greet",
)


Greeter.hello = ext.method(
    activity=activity.Activity(
        label="Greet person", show_start=False, render=greeting_activity
    )
)(Greeter.hello)

ext.expose(Greeter(), name="greet")
