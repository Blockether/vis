"""The source of imports, functions and classes that a checkpoint may run again."""

from __future__ import annotations

import ast
from collections import namedtuple

TYPE_CHECKING = False
if TYPE_CHECKING:
    from typing import TypeAlias

    Declaration: TypeAlias = (
        ast.Import
        | ast.ImportFrom
        | ast.FunctionDef
        | ast.AsyncFunctionDef
        | ast.ClassDef
    )

#: The statements a restore may run: an absolute import, a plain function or a class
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
NOISY = frozenset(("this", "antigravity", "__hello__"))


def is_namedtuple(kind: object) -> bool:
    """A class that `collections.namedtuple` made, without later additions."""
    if type(kind) is not type or kind.__bases__ != (tuple,):
        return False
    fields = kind.__dict__.get("_fields")
    if type(fields) is not tuple or "_field_defaults" not in kind.__dict__:
        return False
    try:
        # `rename=True` makes field names that a plain call refuses.
        usual = namedtuple("_", fields, rename=True)
    except (TypeError, ValueError):
        return False
    # copyreg notes the slots on a class when it pickles an instance.
    return usual._fields == fields and kind.__dict__.keys() <= (
        usual.__dict__.keys() | {"__slotnames__"}
    )


def named_source(name: str, kind: type) -> str:
    """The assignment that makes the namedtuple class `kind` again."""
    defaults = tuple(kind.__dict__["_field_defaults"].values())
    fields = kind.__dict__["_fields"]
    return f"{name} = namedtuple({kind.__name__!r}, {fields!r}, defaults={defaults!r})"


def _named_call(node: ast.stmt) -> tuple[str, ast.Call] | None:
    """The name and the call of an assignment from `_named_source`."""
    if not isinstance(node, ast.Assign) or len(node.targets) != 1:
        return None
    target, call = node.targets[0], node.value
    if (
        isinstance(target, ast.Name)
        and isinstance(call, ast.Call)
        and isinstance(call.func, ast.Name)
        and call.func.id == "namedtuple"
        and len(call.args) == 2
        and [word.arg for word in call.keywords] == ["defaults"]
        and all(_inert(item) for item in (*call.args, call.keywords[0].value))
    ):
        return target.id, call
    return None


def named_class(node: ast.stmt, module: str) -> type | None:
    """Make the namedtuple class of a saved assignment. No name of the session is read."""
    found = _named_call(node)
    if found is None:
        return None
    call = found[1]
    name, fields = (ast.literal_eval(item) for item in call.args)
    defaults = ast.literal_eval(call.keywords[0].value)
    return remake(name, fields, defaults, module)


def remake(
    name: str, fields: tuple[str, ...], defaults: tuple[object, ...], module: str
) -> type:
    """A namedtuple class from its saved parts. A pickle calls it too."""
    return namedtuple(name, fields, rename=True, defaults=defaults, module=module)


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
    if len(tree.body) != 1:
        return False
    named = _named_call(tree.body[0])
    if named is not None:
        return named[0] == name
    if not isinstance(tree.body[0], DECLARATIONS):
        return False
    node = tree.body[0]
    if isinstance(node, (ast.Import, ast.ImportFrom)) and len(node.names) != 1:
        return False
    if isinstance(node, ast.Import):
        if any(alias.name.split(".")[0] in NOISY for alias in node.names):
            return False
    elif isinstance(node, ast.ImportFrom):
        # A relative import needs the package this process is not in.
        if node.level or (node.module or "").split(".")[0] in NOISY:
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
