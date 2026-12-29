"""Local Spaces of sessions."""

from __future__ import annotations

import builtins
from typing import TYPE_CHECKING, TypeAlias

import blockether.vis as _vis
from blockether.vis._backend._transport import _field
from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._wire import _LazyModule

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._types_generated import SpaceRecord
else:
    _types = _LazyModule("blockether.vis._types_generated")


def _spaces(raw: object, maker: Maker) -> list[Space]:
    return maker.many(Space, _field(raw, "spaces", list))


def _council(raw: object, maker: Maker) -> _vis.Council:
    from .council import Council

    return maker.make(Council, raw)


_Record: TypeAlias = "SpaceRecord"


class Space(Entity[_Record]):
    """A Space. It has its own Council log and holds sessions of any project."""

    name: str = field("name", "The name of the Space.")
    color: str | None = field("color", "The color of the space.", None)
    owner_id: str | None = field("owner_id", "The id of the owner.", None)
    session_count: int = field(
        "session_count", "The number of sessions in the space.", 0
    )
    active_at: int | None = field("active_at", "The time of the last activity.", None)
    created_at: int | None = field(
        "created_at", "The time when Vis made the space.", None
    )
    archived_at: int | None = field(
        "archived_at", "The time when Vis archived the space.", None
    )

    @property
    def is_archived(self) -> bool:
        """Return True when the Space is archived."""
        return self.archived_at is not None

    @classmethod
    @operation("Space.list", kind="classmethod", result=_spaces)
    def list(
        cls,
        *,
        archived: str = "exclude",
    ) -> builtins.list[Space]:
        """List Spaces by name."""
        ...

    @classmethod
    @operation(
        "Space.get",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Space, raw),
    )
    def get(cls, id: str) -> Space:
        """Get the Space with this ID."""
        ...

    @classmethod
    @operation(
        "Space.create",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Space, raw),
    )
    def create(
        cls,
        name: str,
        *,
        color: str | None = None,
    ) -> Space:
        """Create a Space."""
        ...

    @classmethod
    @operation(
        "Space.ensure",
        kind="classmethod",
        result=lambda raw, maker: maker.make(Space, raw),
    )
    def ensure(
        cls,
        name: str,
        *,
        color: str | None = None,
    ) -> Space:
        """Get the first Space with this name, or create it."""
        ...

    @operation(
        "Space.update", kind="method", result=lambda raw, maker: maker.make(Space, raw)
    )
    def update(
        self,
        *,
        name: str | None = None,
        color: str | None = None,
        archived: bool | None = None,
    ) -> Space:
        """Change this Space and return its new data."""
        ...

    @operation("Space.delete", kind="method")
    def delete(self, *, delete_sessions: bool = False) -> _types.SpaceDeleted:
        """Delete this Space and, if requested, the sessions that are in no other Space."""
        ...

    @operation("Space.council", kind="method", result=_council)
    def council(self) -> _vis.Council:
        """Get the Council for this Space."""
        ...
