"""Bounded checkpoints: plain data as JSON, other values as pickles, helpers as source."""

from __future__ import annotations

import base64
import io
import json
import math
import operator
import pickle
import re
import types
from itertools import islice
from pathlib import Path

from session_source import (
    TRACKED,
    declaration,
    is_namedtuple,
    named_source,
    remake,
    valid_name,
)

TYPE_CHECKING = False
if TYPE_CHECKING:
    from collections.abc import (
        Buffer,
        Callable,
        Collection,
        Container,
        Iterator,
        Mapping,
    )
    from typing import AnyStr, TypeAlias

    from blockether.vis import _types_generated as _types
    from blockether.vis._wire import JSONValue
    from session_contract import GuestValue, Namespace

    Omission: TypeAlias = _types.RuntimeSessionCaptureReplyValueOmissionsItem
    Definitions: TypeAlias = Mapping[str, tuple[str, str, Callable[[], object]]]
    """The kind, the source and the live value of each declaration by its name."""
    Items: TypeAlias = dict[GuestValue, GuestValue] | Collection[GuestValue]
    Numbered: TypeAlias = dict[int, tuple[int, object, Items]]
    """The number, the value and the items of each container, by its id()."""
    Seen: TypeAlias = dict[str, Numbered]
    """The containers by their tag."""
    Kept: TypeAlias = dict[str, tuple[bytes, GuestValue, tuple[int, int], Seen]]
    """The line, the value, the cost and the containers of each variable, by its name."""
    Row: TypeAlias = tuple[str, GuestValue]
    Bound: TypeAlias = dict[str, tuple[int, int]]
    """The id() of each value and the capture that saw it first, by its name."""
    Held: TypeAlias = dict[str, list[GuestValue]]
    """The containers that the decoder built, by their tag and their number."""

DEPTH = 24
NODES = 1_000_000
#: The limits of one pickle and of all pickles in a checkpoint, for a save and a read.
#: A value over a limit is not saved, never cut.
PICKLE_BYTES = 1 << 20
PICKLES_BYTES = 4 << 20
#: A longer text is encoded again each time: 4 ms for each MB, and no second copy of it.
TEXT_BYTES = 8 << 20
PLAIN = (list, dict, set, tuple, frozenset)
PATH = type(Path())


class TooDeep(ValueError):
    """Plain data below the depth limit. A pickle has no such limit."""


class Budget:
    def __init__(self, maximum: int) -> None:
        self.maximum = maximum
        self.remaining = maximum
        self.nodes = NODES
        self.pickles = PICKLES_BYTES
        #: True if a value had no room that another value took.
        self.short = False
        self.module = ""
        """The module of the classes that the session made."""
        self.names: dict[int, str] = {}
        """The name of each saved declaration by its id(). A pickle refers to it."""
        self.scope: Namespace = {}
        """The restored declarations."""
        self.failed: set[tuple[str, int]] = set()
        self.broken = False
        """The current row has a value that could not be read back."""
        self.alone = True
        """The current line names nothing outside of it, so it can serve again."""

    def charge(self, size: int) -> None:
        self.remaining -= size
        if self.remaining < 0:
            raise ValueError("State value exceeds the capture limit.")

    def visit(self, depth: int) -> None:
        self.nodes -= 1
        if depth > DEPTH:
            raise TooDeep("State value is too complex.")
        if self.nodes < 0:
            raise ValueError("State value is too complex.")


def _match(found: re.Match[AnyStr]) -> tuple[Callable[..., object], tuple[object, ...]]:
    """The search that finds the same match again."""
    text, end = found.string, found.endpos
    for start in dict.fromkeys((found.pos, found.start())):
        for method in (found.re.search, found.re.match, found.re.fullmatch):
            again = method(text, start, end)
            if again is not None and again.regs == found.regs:
                return method, (text, start, end)
    raise TypeError("The match cannot be found again.")


def _seen() -> Seen:
    return {"ref": {}, "setref": {}, "frozenref": {}, "objref": {}}


def _held() -> Held:
    return {"ref": [], "setref": [], "frozenref": [], "objref": []}


class _Sink(io.BytesIO):
    """Stop a pickle at the limit instead of after it."""

    def __init__(self, maximum: int) -> None:
        super().__init__()
        self.maximum = maximum
        self.full = False

    def write(self, data: Buffer, /) -> int:
        if self.tell() + memoryview(data).nbytes > self.maximum:
            self.full = True
            raise ValueError("State value exceeds the capture limit.")
        return super().write(data)


def _pickled(item: GuestValue, budget: Budget, memo: Seen) -> JSONValue:
    """A value that is not plain data. Shared containers and declarations go by reference."""
    budget.alone = False
    seen = memo["objref"]
    if id(item) in seen:
        budget.charge(20)
        return ["objref", seen[id(item)][0]]

    class Pickler(pickle.Pickler):
        def persistent_id(self, obj: object) -> tuple[str, str | int] | None:
            name = budget.names.get(id(obj))
            if name is not None:
                return "name", name
            for tag in ("ref", "setref", "objref"):
                if id(obj) in memo[tag]:
                    return tag, memo[tag][id(obj)][0]
            return None

        def reducer_override(
            self, obj: object
        ) -> tuple[Callable[..., object], tuple[object, ...]]:
            if type(obj) is re.Match:
                return _match(obj)
            if isinstance(obj, type) and is_namedtuple(obj):
                fields = obj.__dict__["_fields"]
                defaults = tuple(obj.__dict__["_field_defaults"].values())
                return remake, (obj.__name__, fields, defaults, obj.__module__)
            return NotImplemented

    room = min(PICKLE_BYTES, budget.pickles, max(0, budget.remaining) * 3 // 4)
    sink = _Sink(room)
    try:
        Pickler(sink, protocol=5).dump(item)
    except (Exception, SystemExit) as error:
        if sink.full:
            budget.short |= room < PICKLE_BYTES
            raise ValueError("The pickle exceeds the capture limit.") from error
        raise ValueError(f"Cannot save a {type(item).__name__}.") from error
    data = base64.b64encode(sink.getvalue()).decode("ascii")
    budget.charge(len(data) + 13)
    budget.pickles -= sink.tell()
    seen[id(item)] = (len(seen), item, ())
    return ["pickle", data]


def _unpickled(data: str, budget: Budget, memo: Held) -> GuestValue:
    """The worker sandbox runs this, like the code of the session. A failure costs its row."""

    class Unpickler(pickle.Unpickler):
        def persistent_load(self, pid: tuple[str, str | int]) -> object:
            tag, key = pid
            if tag == "name":
                return budget.scope[key]  # pyright: ignore[reportArgumentType]
            if (tag, key) in budget.failed:
                raise ValueError("The shared value was not restored.")
            return memo[tag][key]  # pyright: ignore[reportArgumentType, reportCallIssue]

    try:
        # Check the size before the text is decoded.
        if len(data) > (min(PICKLE_BYTES, budget.pickles) + 2) // 3 * 4:
            raise ValueError("The pickle exceeds the read limit.")
        raw = base64.b64decode(data, validate=True)
        budget.pickles -= len(raw)
        value = Unpickler(io.BytesIO(raw)).load()
    except (Exception, SystemExit):
        budget.broken = True
        # Later rows count on the number of this value.
        budget.failed.add(("objref", len(memo["objref"])))
        value = object()
    memo["objref"].append(value)
    return value


def _has_surrogate(text: str) -> bool:
    """True for a name with undecodable bytes. JSON in UTF-8 has no form for it."""
    try:
        text.encode("utf-8")
    except UnicodeEncodeError:
        return True
    return False


def _items(item: GuestValue) -> Items:
    """What a container holds now. Another thread cannot change a built-in one halfway."""
    if not isinstance(item, dict):
        return tuple(item)
    kind = type(item)
    if kind.items is dict.items and kind.__iter__ is dict.__iter__:
        return dict.copy(item)
    return dict(item.items())


def _is_object(kind: type, budget: Budget) -> bool:
    """True for a Counter, or a container class of the session: more than its items."""
    return kind not in PLAIN and (
        kind.__module__ in ("collections", budget.module) or id(kind) in budget.names
    )


def encode(
    item: GuestValue, budget: Budget, depth: int = 0, memo: Seen | None = None
) -> JSONValue:
    budget.visit(depth)
    kind = type(item)
    if item is None or kind is bool:
        budget.charge(5)
        return item
    if memo is None:
        memo = _seen()
    if kind is str and len(item) <= budget.maximum:
        if _has_surrogate(item):
            return _pickled(item, budget, memo)
        budget.charge(2)
        for start in range(0, len(item), 65536):
            chunk = json.encoder.encode_basestring(item[start : start + 65536])
            budget.charge(len(chunk.encode("utf-8")) - 2)
        return item
    if (
        kind is int
        and item.bit_length() <= 4096
        or kind is float
        and math.isfinite(item)
    ):
        budget.charge(len(str(item)))
        return item
    if isinstance(item, Path):
        name = str(item)
        if _has_surrogate(name):
            return _pickled(item, budget, memo)
        budget.charge(10)
        # A subclass can have another text next time.
        budget.alone &= kind is PATH
        return ["path", encode(name, budget, depth + 1)]
    # A read that prints as a summary is bytes all the same.
    if isinstance(item, bytes) and len(item) <= budget.maximum * 3 // 4:
        budget.charge(12 + (len(item) + 2) // 3 * 4)
        return ["bytes", base64.b64encode(item).decode("ascii")]
    if kind is str or isinstance(item, bytes):
        raise ValueError("State value exceeds the capture limit.")
    if isinstance(item, tuple) and is_namedtuple(kind) and id(kind) in budget.names:
        # The class has a name, so its rows stay plain data.
        budget.alone = False
        name = budget.names[id(kind)]
        budget.charge(17 + len(name.encode()) + len(item))
        return ["named", [name, [encode(v, budget, depth + 1, memo) for v in item]]]
    if isinstance(item, tuple) and (
        hasattr(kind, "_fields") or hasattr(kind, "n_fields")
    ):
        return _pickled(item, budget, memo)
    if isinstance(item, PLAIN) and _is_object(kind, budget):
        return _pickled(item, budget, memo)
    if id(item) in memo["objref"]:
        # A deep value of an earlier row is a pickle.
        return _pickled(item, budget, memo)
    held: Items = ()
    if isinstance(item, (list, dict, set)):
        # Number mutable containers before their children, across all data rows.
        tag = "setref" if isinstance(item, set) else "ref"
        seen = memo[tag]
        if id(item) in seen:
            budget.alone = False
            index = seen[id(item)][0]
            budget.charge(len(tag) + 5 + len(str(index)))
            return [tag, index]
        # Refuse a container that is too long, or read it in place: no copy of it.
        if isinstance(item, dict):
            budget.charge(11 + len(item) * 4)
        else:
            budget.charge((11 if isinstance(item, set) else 12) + len(item))
        # Keep even transient values from custom iterators alive to prevent id reuse.
        held = _items(item) if len(item) <= budget.nodes else item
        seen[id(item)] = (len(seen), item, held)
    if isinstance(held, dict):
        # A mapping that prints as a summary holds data only, so a checkpoint
        # keeps it as the mapping it is.
        return [
            "dict",
            [
                [encode(k, budget, depth + 1, memo), encode(v, budget, depth + 1, memo)]
                for k, v in held.items()
            ],
        ]
    for plain in (list, tuple, set, frozenset):
        if isinstance(item, plain):
            # A list that prints as a summary holds data only, so a checkpoint
            # keeps it as the plain list, tuple or set it is.
            frozen = memo["frozenref"]
            immutable = plain in (tuple, frozenset)
            if immutable:
                budget.charge(len(plain.__name__) + 8 + len(item))
                if id(item) in frozen:
                    budget.alone = False
                    budget.charge(16)
                    return ["frozenref", frozen[id(item)][0]]
                held = _items(item)
                # Only the built-in types are sure to hold the same items next time.
                budget.alone &= kind is plain
            children = [encode(v, budget, depth + 1, memo) for v in held]
            if immutable:
                # A child list can finish this tuple first. Keep its encoded
                # children so the decoder registers their mutable references.
                if id(item) in frozen:
                    budget.alone = False
                    budget.charge(24)
                    return ["revisit", [children, frozen[id(item)][0]]]
                frozen[id(item)] = (len(frozen), item, ())
            return [plain.__name__, children]
    if kind is types.FunctionType and item.__dict__:
        raise ValueError("Function attributes cannot be restored from source.")
    return _pickled(item, budget, memo)


def _fill(result: set[GuestValue], items: Iterator[GuestValue], budget: Budget) -> None:
    """Add each item. The hash of a session object runs its code and may fail."""
    for item in items:
        try:
            result.add(item)
        except (Exception, SystemExit):
            budget.broken = True


def decode(
    item: GuestValue, budget: Budget, depth: int = 0, memo: Held | None = None
) -> GuestValue:
    budget.visit(depth)
    kind = type(item)
    if item is None or kind in (bool, str):
        if isinstance(item, str):
            item.encode("utf-8")
        return item
    if (
        kind is int
        and item.bit_length() <= 4096
        or kind is float
        and math.isfinite(item)
    ):
        return item
    if kind is not list or len(item) != 2 or type(item[0]) is not str:
        raise ValueError("Invalid tagged state value.")
    tag, data = item
    if tag == "bytes" and type(data) is str:
        return base64.b64decode(data, validate=True)
    if tag == "path" and type(data) is str:
        # A saved `~` is a name from disk, so it must not expand to the home folder.
        return Path().with_segments(decode(data, budget, depth + 1))
    if memo is None:
        memo = _held()
    if tag == "pickle" and type(data) is str:
        return _unpickled(data, budget, memo)
    if tag in memo:
        if type(data) is not int or not 0 <= data < len(memo[tag]):
            raise ValueError("Invalid state reference.")
        budget.broken |= (tag, data) in budget.failed
        return memo[tag][data]
    if type(data) is not list:
        raise ValueError("Invalid tagged state collection.")
    if tag == "dict":
        result = {}
        memo["ref"].append(result)
        for pair in data:
            if type(pair) is not list or len(pair) != 2:
                raise ValueError("Invalid state entry.")
            key = decode(pair[0], budget, depth + 1, memo)
            value = decode(pair[1], budget, depth + 1, memo)
            try:
                known = key in result
                result[key] = value
            except (Exception, SystemExit):
                # The hash of a session object runs its code. It costs only this row.
                budget.broken = True
                continue
            if known:
                raise ValueError("Duplicate state key.")
        return result
    if tag == "named" and len(data) == 2 and type(data[1]) is list:
        values = [decode(v, budget, depth + 1, memo) for v in data[1]]
        made = budget.scope.get(data[0]) if type(data[0]) is str else None
        if not isinstance(made, type) or not issubclass(made, tuple):
            budget.broken = True
            return tuple(values)
        if not is_namedtuple(made) or len(made.__dict__["_fields"]) != len(values):
            budget.broken = True
            return tuple(values)
        return tuple.__new__(made, values)
    children = (decode(v, budget, depth + 1, memo) for v in data)
    if tag == "list":
        result = []
        memo["ref"].append(result)
        result.extend(children)
        return result
    if tag == "set":
        result = set()
        memo["setref"].append(result)
        _fill(result, children, budget)
        return result
    if tag in ("tuple", "frozenset"):
        if tag == "tuple":
            result = tuple(children)
        else:
            items: set[GuestValue] = set()
            _fill(items, children, budget)
            result = frozenset(items)
        memo["frozenref"].append(result)
        return result
    if tag == "revisit" and len(data) == 2 and type(data[0]) is list:
        for child in data[0]:
            decode(child, budget, depth + 1, memo)
        return decode(["frozenref", data[1]], budget, depth + 1, memo)
    raise ValueError("Unknown state tag.")


def _definitions(
    namespace: Namespace,
    reserved: Container[str],
    definitions: Definitions,
    budget: Budget,
    encoder: json.JSONEncoder,
) -> tuple[bytes, set[str]]:
    """The header naming the declarations, and the names it names."""
    rows = []
    for name, (kind, segment, held) in definitions.items():
        if name in reserved or not valid_name(name):
            continue
        if name not in namespace or held() is not namespace[name]:
            continue
        if kind == "function" and namespace[name].__dict__:
            continue
        if declaration(name, segment):
            budget.charge(len(name.encode()) + len(segment.encode()) + 8)
            rows.append([name, segment])
            budget.names[id(namespace[name])] = name
    for name, value in list(namespace.items()):
        if len(rows) >= TRACKED:
            break
        if name in reserved or not valid_name(name) or id(value) in budget.names:
            continue
        if is_namedtuple(value) and declaration(name, named_source(name, value)):
            segment = named_source(name, value)
            budget.charge(len(name.encode()) + len(segment.encode()) + 8)
            rows.append([name, segment])
            budget.names[id(value)] = name
    header = encoder.encode({"definitions": rows}).encode("utf-8") + b"\n"
    return header, {name for name, _ in rows}


def _newest(rows: list[Row], namespace: Namespace, bound: Bound) -> list[Row]:
    """The rows, the one set last first. `bound` remembers earlier captures."""
    turn = max((at for _, at in bound.values()), default=0) + 1
    for name in bound.keys() - namespace.keys():
        del bound[name]
    for name, value in rows:
        if name not in bound or bound[name][0] != id(value):
            bound[name] = id(value), turn
    return sorted(reversed(rows), key=lambda row: bound[row[0]][1], reverse=True)


def _forget(memo: Seen, sizes: Mapping[str, int]) -> None:
    """Drop the numbers that a failed value took."""
    for tag, seen in memo.items():
        while len(seen) > sizes[tag]:
            seen.popitem()


def _entry(value: GuestValue, budget: Budget, memo: Seen) -> JSONValue:
    """Plain data, or one pickle of the whole value if it nests too deeply."""
    before = budget.remaining, budget.nodes, budget.pickles
    sizes = {tag: len(seen) for tag, seen in memo.items()}
    try:
        return encode(value, budget, memo=memo)
    except TooDeep:
        budget.remaining, budget.nodes, budget.pickles = before
        _forget(memo, sizes)
        return _pickled(value, budget, memo)


def _holds(item: GuestValue, held: Items) -> bool:
    """True if a container has the same objects in the same order as before."""
    now = _items(item)
    if len(now) != len(held) or not all(map(operator.is_, now, held)):
        return False
    if isinstance(now, dict) and isinstance(held, dict):
        return all(map(operator.is_, now.values(), held.values()))
    return True


def _unchanged(row: Row, kept: Kept, budget: Budget, memo: Seen) -> bytes | None:
    """The line of the last capture, if it still says what the value holds."""
    name, value = row
    if name not in kept:
        return None
    line, before, (size, nodes), parts = kept[name]
    if before is not value or size > budget.remaining or nodes > budget.nodes:
        return None
    for tag, entries in parts.items():
        # An earlier line can have a container of this one now. Two key views: Python
        # then walks over the shorter one.
        if not entries.keys().isdisjoint(memo[tag].keys()):
            return None
        try:
            if tag != "frozenref" and not all(
                _holds(item, held) and not _is_object(type(item), budget)
                for _, item, held in entries.values()
            ):
                return None
        except (ValueError, RecursionError):
            # A class of a library can refuse to be read. Then only its name is omitted.
            return None
    budget.remaining -= size
    budget.nodes -= nodes
    for tag, entries in parts.items():
        seen = memo[tag]
        if next(iter(entries.values()))[0] != len(seen):
            # An earlier line has more or fewer containers than before.
            entries = parts[tag] = {
                key: (index, item, held)
                for index, (key, (_, item, held)) in enumerate(
                    entries.items(), len(seen)
                )
            }
        seen.update(entries)
    return line


def _added(seen: Numbered, count: int) -> Numbered:
    """What came after the first `count` containers, without a walk over those."""
    added = list(islice(reversed(seen.items()), len(seen) - count))
    added.reverse()
    return dict(added)


def _encoded(
    rows: list[Row], budget: Budget, encoder: json.JSONEncoder, kept: Kept
) -> Iterator[tuple[str, bytes | str]]:
    """The line of each value, or the reason that it has none."""
    memo = _seen()
    for name, value in rows:
        if line := _unchanged((name, value), kept, budget, memo):
            yield name, line
            continue
        kept.pop(name, None)
        budget.alone = True
        before = budget.remaining, budget.nodes, budget.pickles
        sizes = {tag: len(seen) for tag, seen in memo.items()}
        try:
            if not valid_name(name):
                raise ValueError("Invalid state name.")
            budget.charge(len(name.encode()) + 6)
            entry = _entry(value, budget, memo)
        except (ValueError, RecursionError) as error:
            budget.short |= budget.remaining < 0
            # A restore does not read this value, so later values get its share.
            budget.remaining, budget.nodes, budget.pickles = before
            _forget(memo, sizes)
            yield name, str(error)
            continue
        # One text for each variable: json writes it in C, but iterencode does not.
        line = encoder.encode([name, entry]).encode("utf-8") + b"\n"
        parts = {
            tag: _added(seen, sizes[tag])
            for tag, seen in memo.items()
            if len(seen) > sizes[tag]
        }
        if budget.alone and (parts or len(line) <= TEXT_BYTES):
            cost = before[0] - budget.remaining, before[1] - budget.nodes
            kept[name] = line, value, cost, parts
        yield name, line


def capture(
    namespace: Namespace,
    reserved: Container[str],
    maximum: int,
    omissions: list[Omission],
    max_metadata: int,
    definitions: Definitions | tuple[()] = (),
    bound: Bound | None = None,
    kept: Kept | None = None,
) -> Iterator[bytes]:
    """The declarations, then one line for each value.

    If not all values fit, the ones set last stay. `kept` has the lines of the last
    capture: a value that did not change is not encoded again.
    """
    budget = Budget(maximum)
    budget.module = str(namespace.get("__name__", ""))
    encoder = json.JSONEncoder(
        ensure_ascii=False, allow_nan=False, separators=(",", ":")
    )
    header, restored = _definitions(
        namespace, reserved, definitions or {}, budget, encoder
    )
    if restored:
        yield header
    # Reading a value may run code of the session, and that code may set a name.
    rows = [
        (name, value)
        for name, value in list(namespace.items())
        if name not in reserved
        and name not in restored
        and not (type(name) is str and name.startswith("__"))
    ]
    newest = _newest(rows, namespace, {} if bound is None else bound)
    kept = {} if kept is None else kept
    for name in kept.keys() - {name for name, _ in rows}:
        del kept[name]
    room = budget.remaining, budget.nodes, budget.pickles
    lines = dict(_encoded(rows, budget, encoder, kept))
    if budget.short:
        # Choose by age, then save in the usual order: that keeps shared parts shared.
        budget.remaining, budget.nodes, budget.pickles = room
        lines = dict(_encoded(newest, budget, encoder, kept))
        chosen = [row for row in rows if type(lines[row[0]]) is bytes]
        budget.remaining, budget.nodes, budget.pickles = room
        lines |= dict(_encoded(chosen, budget, encoder, kept))
    omission_bytes = 24
    for name, _ in rows:
        line = lines[name]
        if isinstance(line, bytes):
            yield line
            continue
        omission: Omission = {
            "name": name if valid_name(name) else "<invalid>",
            "reason": line,
        }
        omission_bytes += len(encoder.encode(omission).encode()) + 1
        if omission_bytes > max_metadata:
            raise ValueError("State omissions exceed the metadata limit.")
        omissions.append(omission)


def restore(
    payload: bytes | bytearray,
    reserved: Collection[str],
    declare: Callable[[list[tuple[str, str]]], Namespace] | None = None,
) -> tuple[Namespace, list[tuple[str, str]]]:
    """The saved values and the declarations that re-create the session's names.

    `declare` runs the declarations first: a value may be an instance of one.
    """
    budget = Budget(len(payload))
    result: Namespace = {}
    if not payload:
        return result, []
    end = payload.find(b"\n")
    if end < 0:
        raise ValueError("Incomplete state entry.")
    definitions: list[tuple[str, str]] = []
    # A header names the declarations; a payload without one is data only.
    first = json.loads(payload[:end].decode("utf-8", "strict"))
    start = 0
    if type(first) is dict and "definitions" in first:
        if set(first) != {"definitions"} or type(first["definitions"]) is not list:
            raise ValueError("Invalid state header.")
        if len(first["definitions"]) > TRACKED:
            raise ValueError("Too many definitions.")
        for row in first["definitions"]:
            if type(row) is not list or len(row) != 2:
                raise ValueError("Invalid state definition.")
            name, segment = row
            if (
                not valid_name(name)
                or not declaration(name, segment)
                or any(name == seen for seen, _ in definitions)
            ):
                raise ValueError("Invalid state definition.")
            budget.charge(len(name.encode()) + len(segment.encode()) + 8)
            definitions.append((name, segment))
        start = end + 1
    declared = {name for name, _ in definitions}
    kept = [(name, source) for name, source in definitions if name not in reserved]
    if declare is not None:
        budget.scope = declare(kept)
    memo = _held()
    while start < len(payload):
        end = payload.find(b"\n", start)
        if end < 0:
            raise ValueError("Incomplete state entry.")
        entry = json.loads(payload[start:end].decode("utf-8", "strict"))
        if type(entry) is dict and set(entry) == {"lost"} and end + 1 == len(payload):
            break  # An earlier release ended a checkpoint with the unsaved names.
        if type(entry) is not list or len(entry) != 2:
            raise ValueError("Invalid state entry.")
        name, value = entry
        if not valid_name(name) or name in result or name in declared:
            raise ValueError("Invalid or conflicting state name.")
        sizes = {tag: len(items) for tag, items in memo.items()}
        budget.broken = False
        restored = decode(value, budget, memo=memo)
        if budget.broken:
            # The row is incomplete, and so is each value that shares a part of it.
            for tag, items in memo.items():
                budget.failed.update((tag, at) for at in range(sizes[tag], len(items)))
        else:
            result[name] = restored
        start = end + 1
    # A newly installed tool may own a saved name. Validate the whole payload
    # before dropping collisions so duplicate or malformed entries still fail.
    for name in reserved:
        result.pop(name, None)
    return result, kept
