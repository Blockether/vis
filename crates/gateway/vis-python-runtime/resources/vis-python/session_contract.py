"""Wire vocabulary used before the evaluator loads."""

from __future__ import annotations

TYPE_CHECKING = False
if TYPE_CHECKING:
    from typing import Any, TypeAlias

    from blockether.vis import _types_generated as _types

    GuestValue: TypeAlias = Any
    """A value of the code that the model wrote. Only that code knows its type. This is
    the only `Any` of the session worker."""
    Namespace: TypeAlias = dict[str, GuestValue]
    """The names of a session and their values."""
    GuestDict: TypeAlias = dict[str, GuestValue]
    GuestList: TypeAlias = list[GuestValue]
    GuestTuple: TypeAlias = tuple[GuestValue, ...]
else:
    # The base classes of results. A program sees a plain dict, list or tuple.
    GuestDict, GuestList, GuestTuple = dict, list, tuple

CODEC: _types.RuntimeSessionCodec = {"id": "vis-python-data", "version": 1}
PARAM_KINDS: tuple[_types.CommonParameterKind, ...] = (
    "positional_only",
    "positional_or_keyword",
    "var_positional",
    "keyword_only",
    "var_keyword",
)
