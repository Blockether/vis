"""Phase 8 fixture for #405: a second extension that owns one session."""

from blockether import vis


def _render(*, result, error, **_):
    return vis.activity.ActivityPresentation(
        "Other sessions", str(error) if error else "Created"
    )


ext = vis.Extension(
    name="e2e-other",
    alias="e2e_other",
    description="Second owner for the Phase 8 session checks",
)


class Other:
    """Sessions that only this extension owns."""

    @ext.method(
        tag="mutation",
        activity=vis.activity.Activity(
            label="Create a session", show_start=False, render=_render
        ),
    )
    def create(self) -> dict:
        """Create a session that only this extension owns."""
        return {"session_id": vis.Session.create().id}


ext.expose(Other(), name='e2e_other')
