"""Local session groups, shown as Private Spaces."""

from __future__ import annotations

import builtins

import blockether.vis as _vis
from blockether.vis._backend._transport import _field
from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis.types import SessionGroupDeleted


def _groups(raw: object, maker: Maker) -> list[Group]:
    return maker.many(Group, _field(raw, "groups", list))


def _council(raw: dict, maker: Maker) -> _vis.Council:
    from .council import Council

    return maker.make(Council, raw)


class Group(Entity):
    """A Private Space in one project. Its ID is a local session group ID."""

    name: str = field("name", "The group name.")
    color: str | None = field("color", "The color of the group.", None)
    project_id: str | None = field("project_id", "The id of the project.", None)
    session_count: int = field(
        "session_count", "The number of sessions in the group.", 0
    )
    active_at: int | None = field("active_at", "The time of the last activity.", None)
    created_at: int | None = field(
        "created_at", "The time when Vis made the group.", None
    )
    archived_at: int | None = field(
        "archived_at", "The time when Vis archived the group.", None
    )

    @property
    def is_archived(self) -> bool:
        """Return True when the Private Space is archived."""
        return self.archived_at is not None

    @classmethod
    @operation("Group.list", kind="classmethod", result=_groups)
    def list(
        cls,
        *,
        root: str | None = None,
        project_id: str | None = None,
        archived: str = "exclude",
    ) -> builtins.list[Group]:
        """List Private Spaces in one project, selected by root or project ID."""
        ...

    @classmethod
    @operation(
        "Group.get",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Group, raw),
    )
    def get(cls, id: str) -> Group:
        """Get the Private Space with this local group ID."""
        ...

    @classmethod
    @operation(
        "Group.create",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Group, raw),
    )
    def create(
        cls,
        name: str,
        *,
        root: str | None = None,
        project_id: str | None = None,
        color: str | None = None,
    ) -> Group:
        """Create a Private Space."""
        ...

    @classmethod
    @operation(
        "Group.ensure",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Group, raw),
    )
    def ensure(
        cls,
        name: str,
        *,
        root: str | None = None,
        project_id: str | None = None,
        color: str | None = None,
    ) -> Group:
        """Get or create a Private Space with this name."""
        ...

    @operation(
        "Group.update", kind="method", result=lambda raw, maker: maker.make(Group, raw)
    )
    def update(
        self,
        *,
        name: str | None = None,
        color: str | None = None,
        archived: bool | None = None,
    ) -> Group:
        """Change this Private Space and return its new data."""
        ...

    @operation("Group.delete", kind="method")
    def delete(self, *, delete_sessions: bool = False) -> SessionGroupDeleted:
        """Delete this Private Space and, if requested, its sessions."""
        ...

    @operation("Group.council", kind="method", result=_council)
    def council(self) -> _vis.Council:
        """Get the Council for this Private Space."""
        ...
