"""Bounded checkpoints: plain data as JSON, other values as pickles, helpers as source."""

from __future__ import annotations

import ast
import base64
import io
import json
import math
import pickle
import sys
import types
from pathlib import Path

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
    from typing import TypeAlias

    from blockether.vis import _types_generated as _types
    from blockether.vis._wire import JSONValue
    from session_contract import GuestValue, Namespace

    Omission: TypeAlias = _types.RuntimeSessionCaptureReplyValueOmissionsItem
    Declaration: TypeAlias = (
        ast.Import
        | ast.ImportFrom
        | ast.FunctionDef
        | ast.AsyncFunctionDef
        | ast.ClassDef
    )
    Definitions: TypeAlias = Mapping[str, tuple[str, str, Callable[[], object]]]
    """The kind, the source and the live value of each declaration by its name."""
    Seen: TypeAlias = dict[str, dict[int, tuple[int, object]]]
    """The number of each container that the encoder met, by its tag and its id()."""
    Held: TypeAlias = dict[str, list[GuestValue]]
    """The containers that the decoder built, by their tag and their number."""

DEPTH = 24
NODES = 1_000_000

#: The statements a restore may run: a stdlib import, a plain function or a class
#: of fields and plain methods. The block that made them never runs again.
DECLARATIONS = (
    ast.Import,
    ast.ImportFrom,
    ast.FunctionDef,
    ast.AsyncFunctionDef,
    ast.ClassDef,
)

TRACKED = 512
# These modules print or open a browser at import time.
STDLIB = sys.stdlib_module_names - {"this", "antigravity", "__hello__"}


class Budget:
    def __init__(self, maximum: int) -> None:
        self.maximum = maximum
        self.remaining = maximum
        self.nodes = NODES
        self.names: dict[int, str] = {}
        """The name of each saved declaration by its id(). A pickle refers to it."""
        self.scope: Namespace = {}
        """The restored declarations."""
        self.failed: set[tuple[str, int]] = set()
        self.broken = False
        """The current row has a value that could not be read back."""

    def charge(self, size: int) -> None:
        self.remaining -= size
        if self.remaining < 0:
            raise ValueError("State value exceeds the capture limit.")

    def visit(self, depth: int) -> None:
        self.nodes -= 1
        if self.nodes < 0 or depth > DEPTH:
            raise ValueError("State value is too complex.")


def _seen() -> Seen:
    return {"ref": {}, "setref": {}, "frozenref": {}, "objref": {}}


def _held() -> Held:
    return {"ref": [], "setref": [], "frozenref": [], "objref": []}


class _Sink(io.BytesIO):
    """Stop a pickle at the limit instead of after it."""

    def __init__(self, maximum: int) -> None:
        super().__init__()
        self.maximum = maximum

    def write(self, data: Buffer, /) -> int:
        if self.tell() + memoryview(data).nbytes > self.maximum:
            raise ValueError("State value exceeds the capture limit.")
        return super().write(data)


def _pickled(item: GuestValue, budget: Budget, memo: Seen) -> JSONValue:
    """A value that is not plain data. Shared containers and declarations go by reference."""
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

    sink = _Sink(max(0, budget.remaining) * 3 // 4)
    try:
        Pickler(sink, protocol=5).dump(item)
    except Exception as error:
        raise ValueError(f"Cannot save a {type(item).__name__}.") from error
    data = base64.b64encode(sink.getvalue()).decode("ascii")
    budget.charge(len(data) + 13)
    seen[id(item)] = (len(seen), item)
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
        value = Unpickler(io.BytesIO(base64.b64decode(data, validate=True))).load()
    except Exception:
        budget.broken = True
        # Later rows count on the number of this value.
        budget.failed.add(("objref", len(memo["objref"])))
        value = object()
    memo["objref"].append(value)
    return value


def encode(
    item: GuestValue, budget: Budget, depth: int = 0, memo: Seen | None = None
) -> JSONValue:
    budget.visit(depth)
    kind = type(item)
    if item is None or kind is bool:
        budget.charge(5)
        return item
    if kind is str and len(item) <= budget.maximum:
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
        budget.charge(10)
        return ["path", encode(str(item), budget, depth + 1)]
    # A read that prints as a summary is bytes all the same.
    if isinstance(item, bytes) and len(item) <= budget.maximum * 3 // 4:
        budget.charge(12 + (len(item) + 2) // 3 * 4)
        return ["bytes", base64.b64encode(item).decode("ascii")]
    if kind is str or isinstance(item, bytes):
        raise ValueError("State value exceeds the capture limit.")
    if memo is None:
        memo = _seen()
    if isinstance(item, (list, dict, set, tuple, frozenset)) and (
        kind.__module__ == "collections" or id(kind) in budget.names
    ):
        # A Counter, or a class of the session, is more than its items.
        return _pickled(item, budget, memo)
    if isinstance(item, (list, dict, set)):
        # Number mutable containers before their children, across all data rows.
        tag = "setref" if isinstance(item, set) else "ref"
        seen = memo[tag]
        if id(item) in seen:
            index, _ = seen[id(item)]
            budget.charge(len(tag) + 5 + len(str(index)))
            return [tag, index]
        # Keep even transient values from custom iterators alive to prevent id reuse.
        seen[id(item)] = (len(seen), item)
    if isinstance(item, dict):
        # A mapping that prints as a summary holds data only, so a checkpoint
        # keeps it as the mapping it is.
        budget.charge(11 + len(item) * 4)
        return [
            "dict",
            [
                [encode(k, budget, depth + 1, memo), encode(v, budget, depth + 1, memo)]
                for k, v in item.items()
            ],
        ]
    for plain in (list, tuple, set, frozenset):
        if isinstance(item, plain):
            # A list that prints as a summary holds data only, so a checkpoint
            # keeps it as the plain list, tuple or set it is.
            budget.charge(len(plain.__name__) + 8 + len(item))
            frozen = memo["frozenref"]
            immutable = plain in (tuple, frozenset)
            if immutable and id(item) in frozen:
                budget.charge(16)
                return ["frozenref", frozen[id(item)][0]]
            children = [encode(v, budget, depth + 1, memo) for v in item]
            if immutable:
                # A child list can finish this tuple first. Keep its encoded
                # children so the decoder registers their mutable references.
                if id(item) in frozen:
                    budget.charge(24)
                    return ["revisit", [children, frozen[id(item)][0]]]
                frozen[id(item)] = (len(frozen), item)
            return [plain.__name__, children]
    if kind is types.FunctionType and item.__dict__:
        raise ValueError("Function attributes cannot be restored from source.")
    return _pickled(item, budget, memo)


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
            if key in result:
                raise ValueError("Duplicate state key.")
            result[key] = decode(pair[1], budget, depth + 1, memo)
        return result
    children = (decode(v, budget, depth + 1, memo) for v in data)
    if tag == "list":
        result = []
        memo["ref"].append(result)
        result.extend(children)
        return result
    if tag == "set":
        result = set()
        memo["setref"].append(result)
        result.update(children)
        return result
    if tag in ("tuple", "frozenset"):
        result = tuple(children) if tag == "tuple" else frozenset(children)
        memo["frozenref"].append(result)
        return result
    if tag == "revisit" and len(data) == 2 and type(data[0]) is list:
        for child in data[0]:
            decode(child, budget, depth + 1, memo)
        return decode(["frozenref", data[1]], budget, depth + 1, memo)
    raise ValueError("Unknown state tag.")


def _binds(node: Declaration) -> set[str]:
    """The names the declaration `node` binds."""
    if isinstance(node, ast.Import):
        return {alias.asname or alias.name.split(".")[0] for alias in node.names}
    if isinstance(node, ast.ImportFrom):
        return {alias.asname or alias.name for alias in node.names if alias.name != "*"}
    return {node.name}


def _inert(node: ast.expr) -> bool:
    """A literal is inert: building it runs no code."""
    if isinstance(node, ast.Constant):
        return True
    if isinstance(node, (ast.Tuple, ast.List, ast.Set)):
        return all(_inert(item) for item in node.elts)
    if isinstance(node, ast.Dict):
        return all(_inert(k) for k in node.keys if k is not None) and all(
            _inert(v) for v in node.values
        )
    return (
        isinstance(node, ast.UnaryOp)
        and isinstance(node.op, (ast.USub, ast.UAdd, ast.Invert, ast.Not))
        and _inert(node.operand)
    )


def _lookup(node: ast.expr | None) -> bool:
    """An annotation of lookups, strings and unions runs no call of its own."""
    if node is None:
        return True
    if isinstance(node, ast.Constant):
        return isinstance(node.value, (str, type(None)))
    if isinstance(node, ast.Name):
        return True
    if isinstance(node, ast.Attribute):
        return _lookup(node.value)
    if isinstance(node, ast.Subscript):
        return _lookup(node.value) and _lookup(node.slice)
    if isinstance(node, (ast.Tuple, ast.List)):
        return all(_lookup(item) for item in node.elts)
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.BitOr):
        return _lookup(node.left) and _lookup(node.right)
    return False


def _callee(node: ast.expr) -> str:
    """The last name of `field` or `dataclasses.field`."""
    if isinstance(node, ast.Attribute) and isinstance(node.value, ast.Name):
        return node.attr
    return node.id if isinstance(node, ast.Name) else ""


def _fixed(node: ast.expr) -> bool:
    """The value of a class field: a literal, `auto()` or `field(...)`."""
    if isinstance(node, ast.Call):
        return _callee(node.func) in ("auto", "field") and all(
            _inert(item) or _lookup(item)
            for item in (*node.args, *(word.value for word in node.keywords))
        )
    return _inert(node)


def _member(node: ast.stmt) -> bool:
    if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
        return _plain(node, ("property", "staticmethod", "classmethod"))
    if isinstance(node, ast.AnnAssign):
        return (
            isinstance(node.target, ast.Name)
            and _lookup(node.annotation)
            and (node.value is None or _fixed(node.value))
        )
    if isinstance(node, ast.Assign):
        return all(isinstance(item, ast.Name) for item in node.targets) and _fixed(
            node.value
        )
    return isinstance(node, ast.Pass) or (
        isinstance(node, ast.Expr) and isinstance(node.value, ast.Constant)
    )


def _plain_class(node: ast.ClassDef) -> bool:
    """A class, or a dataclass, whose body only declares fields and methods."""
    for item in node.decorator_list:
        call = item.func if isinstance(item, ast.Call) else item
        words = item.keywords if isinstance(item, ast.Call) else []
        if _callee(call) != "dataclass" or isinstance(item, ast.Call) and item.args:
            return False
        if not all(_inert(word.value) for word in words):
            return False
    return (
        not node.keywords
        and all(_lookup(base) for base in node.bases)
        and all(_member(item) for item in node.body)
    )


def _plain(
    node: ast.FunctionDef | ast.AsyncFunctionDef, decorators: tuple[str, ...] = ()
) -> bool:
    """A function whose defaults and annotations run nothing."""
    if not _lookup(node.returns) or not all(
        isinstance(item, ast.Name) and item.id in decorators
        for item in node.decorator_list
    ):
        return False
    args = node.args
    annotated = [
        item.annotation for item in (*args.posonlyargs, *args.args, *args.kwonlyargs)
    ]
    for extra in (args.vararg, args.kwarg):
        if extra is not None:
            annotated.append(extra.annotation)
    if not all(_lookup(item) for item in annotated):
        return False
    defaults = [*args.defaults, *(item for item in args.kw_defaults if item)]
    return all(_inert(item) for item in defaults)


def declaration(name: str, segment: object) -> bool:
    """True when `segment` is ONE declaration that binds `name`, and nothing else."""
    if type(segment) is not str or len(segment.encode("utf-8", "strict")) > 1 << 20:
        return False
    try:
        tree = ast.parse(segment)
    except (SyntaxError, ValueError):
        return False
    if len(tree.body) != 1 or not isinstance(tree.body[0], DECLARATIONS):
        return False
    node = tree.body[0]
    if isinstance(node, (ast.Import, ast.ImportFrom)) and len(node.names) != 1:
        return False
    if isinstance(node, ast.Import):
        if any(alias.name.split(".")[0] not in STDLIB for alias in node.names):
            return False
    elif isinstance(node, ast.ImportFrom):
        # A relative import needs the package this process is not in.
        if node.level or (node.module or "").split(".")[0] not in STDLIB:
            return False
    elif isinstance(node, ast.ClassDef):
        if not _plain_class(node):
            return False
    elif not _plain(node):
        return False
    return name in _binds(node)


def valid_name(name: object) -> bool:
    return (
        type(name) is str
        and name.isidentifier()
        and not name.startswith("__")
        and len(name.encode()) <= 1024
    )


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
    header = encoder.encode({"definitions": rows}).encode("utf-8") + b"\n"
    return header, {name for name, _ in rows}


def capture(
    namespace: Namespace,
    reserved: Container[str],
    maximum: int,
    omissions: list[Omission],
    max_metadata: int,
    definitions: Definitions | tuple[()] = (),
) -> Iterator[bytes]:
    """The declarations, then one line for each value."""
    budget = Budget(maximum)
    encoder = json.JSONEncoder(
        ensure_ascii=False, allow_nan=False, separators=(",", ":")
    )
    restored = frozenset()
    if definitions:
        header, restored = _definitions(
            namespace, reserved, definitions, budget, encoder
        )
        yield header
    omission_bytes = 24
    memo = _seen()
    # Reading a value may run code of the session, and that code may set a name.
    for name, value in list(namespace.items()):
        if name in reserved or name in restored:
            continue
        if type(name) is str and name.startswith("__"):
            continue
        before = budget.remaining, budget.nodes
        sizes = {tag: len(seen) for tag, seen in memo.items()}
        try:
            if not valid_name(name):
                raise ValueError("Invalid state name.")
            budget.charge(len(name.encode()) + 6)
            entry = encode(value, budget, memo=memo)
        except (ValueError, RecursionError) as error:
            # A restore does not read this value, so later values get its share.
            budget.remaining, budget.nodes = before
            for tag, seen in memo.items():
                while len(seen) > sizes[tag]:
                    seen.popitem()
            omission: Omission = {
                "name": name if valid_name(name) else "<invalid>",
                "reason": str(error),
            }
            omission_bytes += len(encoder.encode(omission).encode()) + 1
            if omission_bytes > max_metadata:
                raise ValueError(
                    "State omissions exceed the metadata limit."
                ) from error
            omissions.append(omission)
            continue
        # One text for each variable: json writes it in C, but iterencode does not.
        yield encoder.encode([name, entry]).encode("utf-8") + b"\n"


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
