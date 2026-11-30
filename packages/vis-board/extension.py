"""Register the global Board app and its tools."""

from blockether.vis import Extension
from blockether.vis.activity import Activity

from vis_board import tools
from vis_board.app import BOARD
from vis_board.start import settings

ext = Extension(
    "vis-board",
    description="Plan and track the issues of all projects through the SDLC flow.",
    alias="board",
)
settings(ext.setting)


@ext.app(placement="global", key="board", title="Board", icon="board")
def open_board(app):
    """Open the Board app of all projects."""
    BOARD.open(open_board)


class _BoardTools:
    list_issues = staticmethod(
        ext.method(
            tools.list_issues,
            tag="observation",
            activity=Activity(label="List board issues", show_start=False),
        )
    )
    create_issue = staticmethod(
        ext.method(
            tools.create_issue,
            tag="mutation",
            activity=Activity(label="Make a board issue", show_start=False),
        )
    )
    change_issue = staticmethod(
        ext.method(
            tools.change_issue,
            tag="mutation",
            activity=Activity(label="Change a board issue", show_start=False),
        )
    )
    move_issue = staticmethod(
        ext.method(
            tools.move_issue,
            tag="mutation",
            activity=Activity(label="Move a board issue", show_start=False),
        )
    )
    delete_issue = staticmethod(
        ext.method(
            tools.delete_issue,
            tag="mutation",
            activity=Activity(label="Delete a board issue", show_start=False),
        )
    )


ext.expose(_BoardTools(), name="board")
