"""Compile tool contracts and records that the host reads."""

from __future__ import annotations
import __future__

import ast
import builtins
import inspect
import math
import os
import re
import sys
from collections.abc import Callable, Iterator, Mapping, Sequence
from collections.abc import MutableMapping as _MutableMapping
from dataclasses import MISSING, dataclass, field, fields, is_dataclass
from functools import cached_property
from os import PathLike
from types import FunctionType, MethodType, ModuleType, UnionType
from typing import (
    Annotated,
    Any,
    ClassVar,
    Literal,
    NotRequired,
    Optional,
    TypeAlias,
    TypedDict,
    Union,
    cast,
    get_args,
    get_origin,
)

from ._activity_runtime import activity_call, activity_spec
from ._wire import JSONValue
from .activity import Activity

SymbolTag: TypeAlias = Literal["observation", "mutation", "verification", "external"]
_DEFAULT_SYMBOL_TAG: SymbolTag = "observation"


class _ContractField(TypedDict):
    name: str
    type: _ContractType
    required: bool
    has_default: bool
    default_is_none: bool


class _ContractType(TypedDict):
    kind: Literal[
        "any",
        "null",
        "scalar",
        "opaque",
        "unresolved",
        "union",
        "literal",
        "generic",
        "record",
        "reference",
    ]
    name: str
    description: NotRequired[str]
    fields: NotRequired[list[_ContractField]]
    arguments: NotRequired[list[_ContractType]]
    values: NotRequired[list[str | int | bool | None]]
    variadic: NotRequired[bool]
    sequence_field: NotRequired[str]


_ParameterKind = Literal[
    "positional_only",
    "positional_or_keyword",
    "var_positional",
    "keyword_only",
    "var_keyword",
]


class _ContractParameter(_ContractField):
    kind: str
    default_source: str | None


class _CallableContract(TypedDict):
    version: Literal[1]
    name: str
    tag: str
    description: str
    signature: str
    parameters: list[_ContractParameter]
    returns: _ContractType


class _SymbolSpec(TypedDict):
    marker: Literal["symbol"]
    fn: Callable[..., object]
    name: str
    tag: str
    hidden: bool
    doc: str
    contract: _CallableContract
    params: list[str]
    varargs: bool
    activity: NotRequired[dict[str, JSONValue] | None]
    detachable: NotRequired[bool]


class _NamespaceSpec(TypedDict):
    marker: Literal["namespace"]
    name: str
    methods: list[_SymbolSpec]


_SequenceContainer = (
    type[list[object]]
    | type[tuple[object, ...]]
    | type[set[object]]
    | type[frozenset[object]]
)
_ArgumentShape = (
    tuple[Literal["any"]]
    | tuple[Literal["plain"], type]
    | tuple[Literal["literal"], tuple[object, ...]]
    | tuple[Literal["record"], type, Mapping[str, object]]
    | tuple[Literal["union"], tuple["_ArgumentShape", ...]]
    | tuple[Literal["fixed"], tuple["_ArgumentShape", ...]]
    | tuple[Literal["sequence"], _SequenceContainer, "_ArgumentShape"]
    | tuple[Literal["mapping"], "_ArgumentShape"]
)


class _AutomationRules(TypedDict):
    key: str
    kinds: list[str]
    sessions: list[str]
    triggers: int
    name: int
    doc: int


class _KeyRule(TypedDict):
    pattern: str


class _CommandKeyRule(_KeyRule):
    minLength: int
    maxLength: int


class _ActionKeyRule(_KeyRule):
    maxLength: int


class _LabelKeyRule(TypedDict):
    minLength: int
    maxLength: int


class _KeybindingRules(TypedDict):
    key: _KeyRule
    command: _CommandKeyRule
    action: _ActionKeyRule
    label: _LabelKeyRule
    group: _LabelKeyRule


def _is_derived_source(cls: object) -> bool:
    """Whether a result of `cls` also sends its properties and its own `str` text.

    Only dataclass models of extensions qualify. Vis SDK classes keep their wire shape.
    """
    return (
        isinstance(cls, type)
        and is_dataclass(cls)
        and not str(cls.__module__).startswith("blockether.vis")
    )


def _derived_names(cls: type) -> tuple[str, ...]:
    """The public properties that a result of `cls` sends as fields, in class order.

    `property` and `functools.cached_property` count. Declared fields keep their own value.
    """
    if not _is_derived_source(cls):
        return ()
    declared = {f.name for f in fields(cls)}
    candidates = dict.fromkeys(
        name
        for klass in reversed(cls.__mro__)
        for name in vars(klass)
        if not name.startswith("_") and name not in declared
    )
    return tuple(
        name
        for name in candidates
        if isinstance(inspect.getattr_static(cls, name), (property, cached_property))
    )


def _derived_text(value: object) -> str | None:
    """`str(value)` for a dataclass model whose class defines its own `__str__`.

    A failing `__str__` sends no text.
    """
    cls = type(value)
    if not _is_derived_source(cls) or cls.__str__ is object.__str__:
        return None
    try:
        return str(value)
    except Exception:
        return None


def _symbol_tags() -> tuple[str, ...]:
    """The kind of work of a tool call. The symbol schema owns the names."""
    from blockether.vis import _contracts

    return tuple(
        _contracts.definition("symbol", "callable")["properties"]["tag"]["enum"]
    )


def _symbol_tag_names(tag: object) -> str | None:
    """The tag names when `tag` is not one of them, else None."""
    if isinstance(tag, str) and tag == _DEFAULT_SYMBOL_TAG:
        return None
    tags = _symbol_tags()
    return None if tag in tags else ", ".join(tags)


def _annotation_target(fn: Callable[..., object]) -> Callable[..., object]:
    """Follow the signature's wrapper chain while preserving method binding."""
    target = inspect.unwrap(fn, stop=lambda f: hasattr(f, "__signature__"))
    if inspect.ismethod(fn) and inspect.isfunction(target):
        return MethodType(target, fn.__self__)
    return target


def _inert_signature(fn: Callable[..., object]) -> inspect.Signature:
    fn = _annotation_target(fn)
    # Even annotationlib.Format.STRING can execute deferred annotations in 3.14.
    # Inspect a structural clone; future/stringized annotations need no clone.
    target = fn.__func__ if inspect.ismethod(fn) else fn
    if (
        inspect.isfunction(target)
        and getattr(target, "__annotate__", None) is not None
        and not target.__code__.co_flags & __future__.annotations.compiler_flag
    ):
        clone = FunctionType(
            target.__code__,
            target.__globals__,
            target.__name__,
            target.__defaults__,
            target.__closure__,
        )
        clone.__kwdefaults__ = target.__kwdefaults__
        clone.__annotations__ = {}
        actual = MethodType(clone, fn.__self__) if inspect.ismethod(fn) else clone
        signature = inspect.signature(actual, eval_str=False)
        unknown = "deferred annotation; use from __future__ import annotations"
        return signature.replace(
            parameters=[
                p.replace(annotation=unknown) for p in signature.parameters.values()
            ],
            return_annotation=unknown,
        )
    return inspect.signature(fn, eval_str=False)


def _annotation_name(node: ast.expr, namespace: Mapping[str, object]) -> object:
    """Resolve names statically. Never import modules or run annotation expressions."""
    if isinstance(node, ast.Name):
        return namespace.get(
            node.id, vars(builtins).get(node.id, inspect.Signature.empty)
        )
    if isinstance(node, ast.Attribute):
        parent = _annotation_name(node.value, namespace)
        if isinstance(parent, ModuleType) or inspect.isclass(parent):
            return vars(parent).get(node.attr, inspect.Signature.empty)
    return inspect.Signature.empty


def _contract_type(
    annotation: object, namespace: Mapping[str, object], seen: tuple[object, ...] = ()
) -> _ContractType:
    if annotation is inspect.Signature.empty or annotation is Any:
        return {"kind": "any", "name": "Any"}
    if annotation is None or annotation is type(None):
        return {"kind": "null", "name": "None"}
    if isinstance(annotation, str):
        if annotation in seen:
            return {"kind": "reference", "name": annotation}
        seen = (*seen, annotation)
        try:
            node = ast.parse(annotation, mode="eval").body
        except (SyntaxError, ValueError):
            return {"kind": "unresolved", "name": annotation}
        return _contract_ast(node, namespace, seen)
    origin = get_origin(annotation)
    args = get_args(annotation)
    if origin is Annotated:
        result = _contract_type(args[0], namespace, seen)
        descriptions = [value for value in args[1:] if type(value) is str]
        if descriptions:
            result["description"] = "\n".join(descriptions)
        return result
    if origin in (Union, UnionType):
        return {
            "kind": "union",
            "name": "union",
            "arguments": [_contract_type(a, namespace, seen) for a in args],
        }
    if origin is Literal:
        return {
            "kind": "literal",
            "name": "Literal",
            "values": [a for a in args if type(a) in (str, int, bool, type(None))],
        }
    if origin is tuple and len(args) == 2 and args[1] is Ellipsis:
        return {
            "kind": "generic",
            "name": "tuple",
            "variadic": True,
            "arguments": [_contract_type(args[0], namespace, seen)],
        }
    if origin is not None:
        return {
            "kind": "generic",
            "name": getattr(origin, "__name__", "generic"),
            "arguments": [_contract_type(a, namespace, seen) for a in args],
        }
    if inspect.isclass(annotation):
        name = annotation.__name__
        if annotation in seen:
            return {"kind": "reference", "name": name}
        if is_dataclass(annotation):
            module = sys.modules.get(annotation.__module__)
            scope = vars(module) if module else namespace
            doc = inspect.getdoc(annotation) or ""
            record_fields: list[_ContractField] = []
            result: _ContractType = {
                "kind": "record",
                "name": name,
                "fields": record_fields,
            }
            from ._declare import _items_field

            if (
                sequence_field := _items_field(annotation, scope, _annotation_name)
            ) is not None:
                result["sequence_field"] = sequence_field
            if doc and not doc.startswith(name + "("):
                result["description"] = doc
            for item in fields(annotation):
                if not item.name.startswith("_"):
                    has_default = (
                        item.default is not MISSING
                        or item.default_factory is not MISSING
                    )
                    record_fields.append(
                        {
                            "name": item.name,
                            "type": _contract_type(
                                item.type, scope, (*seen, annotation)
                            ),
                            "required": not has_default,
                            "has_default": has_default,
                            "default_is_none": item.default is None,
                        }
                    )
            return result
        return {
            "kind": "scalar"
            if annotation in (str, int, float, bool, bytes)
            else "opaque",
            "name": name,
        }
    return {"kind": "unresolved", "name": type(annotation).__name__}


def _contract_ast(
    node: ast.expr, namespace: Mapping[str, object], seen: tuple[object, ...]
) -> _ContractType:
    if isinstance(node, ast.Constant):
        if node.value is None:
            return _contract_type(None, namespace, seen)
        if isinstance(node.value, str):
            return _contract_type(node.value, namespace, seen)
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.BitOr):
        return {
            "kind": "union",
            "name": "union",
            "arguments": [
                _contract_ast(n, namespace, seen) for n in (node.left, node.right)
            ],
        }
    if isinstance(node, ast.Subscript):
        base = _annotation_name(node.value, namespace)
        nodes = node.slice.elts if isinstance(node.slice, ast.Tuple) else [node.slice]
        if base is Annotated and nodes:
            result = _contract_ast(nodes[0], namespace, seen)
            descriptions = [
                n.value
                for n in nodes[1:]
                if isinstance(n, ast.Constant) and type(n.value) is str
            ]
            if descriptions:
                result["description"] = "\n".join(descriptions)
            return result
        if base is Literal:
            return {
                "kind": "literal",
                "name": "Literal",
                "values": [
                    cast("str | int | bool | None", n.value)
                    for n in nodes
                    if isinstance(n, ast.Constant)
                    and type(n.value) in (str, int, bool, type(None))
                ],
            }
        if base in (Union, Optional):
            arguments = [_contract_ast(n, namespace, seen) for n in nodes]
            if base is Optional:
                arguments.append(_contract_type(None, namespace, seen))
            return {"kind": "union", "name": "union", "arguments": arguments}
        if base is not inspect.Signature.empty and (
            get_origin(base) is not None
            or base in (list, tuple, dict, set, frozenset, Sequence, Mapping, PathLike)
        ):
            actual = get_origin(base) or base
            if (
                actual is tuple
                and len(nodes) == 2
                and isinstance(nodes[1], ast.Constant)
                and nodes[1].value is Ellipsis
            ):
                return {
                    "kind": "generic",
                    "name": "tuple",
                    "variadic": True,
                    "arguments": [_contract_ast(nodes[0], namespace, seen)],
                }
            return {
                "kind": "generic",
                "name": cast(type, actual).__name__,
                "arguments": [_contract_ast(n, namespace, seen) for n in nodes],
            }
    resolved = _annotation_name(node, namespace)
    if resolved is not inspect.Signature.empty:
        return _contract_type(resolved, namespace, seen)
    return {"kind": "unresolved", "name": ast.unparse(node)}


def _default_source(value: object) -> str | None:
    """Render exact builtin literals within an inspection budget, without user code."""
    remaining, chunks, active = 4096, [], set()

    def emit(text: str) -> None:
        nonlocal remaining
        remaining -= len(text)
        if remaining < 0:
            raise ValueError("default exceeds the inspection budget")
        chunks.append(text)

    def render(item: object, depth: int) -> None:
        if item is None or item is Ellipsis or type(item) is bool:
            emit("..." if item is Ellipsis else repr(item))
        elif type(item) is int:
            if item.bit_length() > remaining * 4:
                raise ValueError("integer exceeds the inspection budget")
            emit(repr(item))
        elif type(item) is float or type(item) is complex:
            if not math.isfinite(item.real) or not math.isfinite(item.imag):
                raise ValueError("nonfinite default has no literal representation")
            emit(repr(item))
        elif type(item) is str or type(item) is bytes:
            if len(item) > remaining:
                raise ValueError("string exceeds the inspection budget")
            emit(repr(item))
        elif (
            type(item) is tuple
            or type(item) is list
            or type(item) is dict
            or type(item) is set
        ):
            if depth >= 8:
                raise ValueError("default nesting exceeds the inspection budget")
            if id(item) in active or len(item) > remaining:
                raise ValueError("cyclic or oversized default")
            if type(item) is set and not item:
                emit("set()")
                return
            active.add(id(item))
            try:
                emit("(" if type(item) is tuple else "[" if type(item) is list else "{")
                for index, child in enumerate(
                    item.items() if type(item) is dict else item
                ):
                    if index:
                        emit(", ")
                    if type(item) is dict:
                        key, value = cast("tuple[object, object]", child)
                        render(key, depth + 1)
                        emit(": ")
                        render(value, depth + 1)
                    else:
                        render(child, depth + 1)
                if type(item) is tuple and len(item) == 1:
                    emit(",")
                emit(")" if type(item) is tuple else "]" if type(item) is list else "}")
            finally:
                active.remove(id(item))
        else:
            raise ValueError("opaque default")

    try:
        render(value, 0)
    except (ValueError, RuntimeError):
        return None
    return "".join(chunks)


def _callable_contract(
    fn: Callable[..., object], name: str, tag: str, doc: str
) -> _CallableContract:
    # No evaluation or imports are needed to derive the portable description.
    signature = _inert_signature(fn)
    target = _annotation_target(fn)
    namespace = getattr(target, "__globals__", {})
    parameters, safe = [], []
    for item in signature.parameters.values():
        has_default = item.default is not inspect.Parameter.empty
        default_source = _default_source(item.default) if has_default else None
        annotated = item.annotation is not inspect.Parameter.empty
        spec = _contract_type(item.annotation, namespace)
        parameters.append(
            {
                "name": item.name,
                "kind": item.kind.name.lower(),
                "required": not has_default
                and item.kind not in (item.VAR_POSITIONAL, item.VAR_KEYWORD),
                "has_default": has_default,
                "default_is_none": item.default is None,
                "default_source": default_source,
                "type": spec,
            }
        )
        safe.append(
            item.replace(
                annotation=_SignatureSource(_contract_type_source(spec))
                if annotated
                else inspect.Parameter.empty,
                default=_SignatureSource(
                    default_source if default_source is not None else "..."
                )
                if has_default
                else inspect.Parameter.empty,
            )
        )
    returns = _contract_type(signature.return_annotation, namespace)
    # The signature text reads as `inspect.signature` prints it — parameters,
    # annotations and return — with inert literal defaults, so a sandbox can stamp it
    # onto the tool it binds and `inspect`/`typing` there answer the same facts.
    portable = signature.replace(
        parameters=safe,
        return_annotation=_SignatureSource(_contract_type_source(returns))
        if signature.return_annotation is not inspect.Signature.empty
        else inspect.Signature.empty,
    )
    return {
        "version": 1,
        "name": name,
        "tag": tag,
        "description": doc,
        "signature": str(portable),
        "parameters": parameters,
        "returns": returns,
    }


#: The keys of a record that crossed the host boundary as JSON data: its class name
#: and its public fields (Blockether/vis#427).
_RECORD_NAME = "__vis_object__"
_RECORD_FIELDS = "__vis_attrs__"


class _ArgumentMismatch(TypeError):
    """A host call argument that does not fit the record its parameter declares."""


class _Unfit:
    """Why a value does not take an argument shape, and where in the argument."""

    __slots__ = ("path", "reason")

    def __init__(self, reason: str, path: str = "") -> None:
        self.reason = reason
        self.path = path

    def at(self, step: str) -> _Unfit:
        """This misfit one step deeper: `step` is like `[2]` or `.name`."""
        return _Unfit(self.reason, step + self.path)


def _sent_record(value: object) -> tuple[str, Mapping[object, object]] | None:
    """`(class name, fields)` of a record sent across the host boundary, else None."""
    if isinstance(value, Mapping) and {
        _RECORD_NAME,
        _RECORD_FIELDS,
    } <= value.keys() <= {
        _RECORD_NAME,
        _RECORD_FIELDS,
        "__vis_sequence_field__",
        "__vis_text__",
    }:
        name, attrs = value[_RECORD_NAME], value[_RECORD_FIELDS]
        if isinstance(name, str) and isinstance(attrs, Mapping):
            return name, attrs
    return None


def _plain_data(value: object) -> object:
    """`value` with each sent record read as a dict of its fields, at any depth.

    Data without a sent record stays the same object.
    """
    sent = _sent_record(value)
    if sent is not None:
        return {key: _plain_data(item) for key, item in sent[1].items()}
    if isinstance(value, Mapping):
        items = {key: _plain_data(item) for key, item in value.items()}
        return value if all(items[key] is value[key] for key in items) else items
    if isinstance(value, list):
        items = [_plain_data(item) for item in value]
        return (
            value if all(a is b for a, b in zip(items, value, strict=True)) else items
        )
    return value


def _type_label(cls: object) -> str:
    """`module.Name` of `cls` for a message. Builtins keep their bare name."""
    if cls is type(None):
        return "None"
    name = getattr(cls, "__qualname__", None) or getattr(cls, "__name__", None)
    module = getattr(cls, "__module__", None)
    if name is None:
        return repr(cls)
    return name if module in (None, "builtins") else f"{module}.{name}"


def _value_label(value: object) -> str:
    """The type of an argument for a message. Never the value itself."""
    sent = _sent_record(value)
    if sent is not None:
        return f"record {sent[0]}"
    return _type_label(type(value))


def _shape_label(shape: _ArgumentShape) -> str:
    """An argument shape as annotation text for a message."""
    if shape[0] == "any":
        return "Any"
    if shape[0] == "plain" or shape[0] == "record":
        return _type_label(shape[1])
    if shape[0] == "literal":
        return "Literal[" + ", ".join(repr(value) for value in shape[1]) + "]"
    if shape[0] == "union":
        return " | ".join(_shape_label(member) for member in shape[1])
    if shape[0] == "sequence":
        return f"{shape[1].__name__}[{_shape_label(shape[2])}]"
    if shape[0] == "fixed":
        return "tuple[" + ", ".join(_shape_label(item) for item in shape[1]) + "]"
    return f"dict[str, {_shape_label(shape[1])}]"


def _misfit(shape: _ArgumentShape, value: object) -> _Unfit:
    """The plain `_Unfit` of `value` for `shape`: what it expects and what came."""
    return _Unfit(f"expected {_shape_label(shape)}, got {_value_label(value)}")


def _call_arguments(
    fn: Callable[..., object], args: Sequence[object], kwargs: Mapping[str, object]
) -> tuple[list[object], dict[str, object]]:
    """Rebuild the records a host call carried as JSON data, keeping its call shape.

    An argument crosses the host boundary as JSON, so a record arrives as its class
    name and its public fields, or as a dict of its fields. A parameter annotated
    with a dataclass gets that dataclass back, built through its constructor. This
    also works inside a union, list, tuple, set or dict annotation and in the
    fields of a nested record (Blockether/vis#289). In a union, the class name of
    a sent record selects the record member of that name. A dict that fits two
    record members is ambiguous. One bare string for a sequence of strings
    becomes one item, not one item for each character (Blockether/vis#324).
    Annotations resolve statically, as for tool contracts.

    An argument that does not fit a parameter that expects a record raises
    `_ArgumentMismatch` before the call, with its path, the expected type and
    the type that came, never its value (Blockether/vis#427). A value that does
    not fit any other annotation stays as it arrived, with sent records read as
    plain dicts. So does every argument of a call that the signature cannot bind:
    the call itself reports that mistake.
    """
    try:
        # A wrapper around a bound method must not unwrap past the binding.
        target = inspect.unwrap(
            fn, stop=lambda f: hasattr(f, "__signature__") or inspect.ismethod(f)
        )
        signature = _inert_signature(target)
        signature.bind(*args, **kwargs)
    except (TypeError, ValueError):
        return (
            [_plain_data(value) for value in args],
            {key: _plain_data(value) for key, value in kwargs.items()},
        )
    namespace = getattr(_annotation_target(target), "__globals__", {})
    parameters = list(signature.parameters.values())
    positional = [
        p for p in parameters if p.kind in (p.POSITIONAL_ONLY, p.POSITIONAL_OR_KEYWORD)
    ]
    named = {
        p.name: p
        for p in parameters
        if p.kind in (p.POSITIONAL_OR_KEYWORD, p.KEYWORD_ONLY)
    }
    extra = next((p for p in parameters if p.kind is p.VAR_POSITIONAL), None)
    keywords = next((p for p in parameters if p.kind is p.VAR_KEYWORD), None)
    shapes = {}

    def rebuilt(parameter: inspect.Parameter | None, value: object) -> object:
        if parameter is None:
            return _plain_data(value)
        if parameter.name not in shapes:
            shapes[parameter.name] = _argument_shape(parameter.annotation, namespace)
        result = _rebuilt_value(shapes[parameter.name], value)
        if isinstance(result, _Unfit):
            raise _ArgumentMismatch(
                f"argument `{parameter.name}{result.path}`: {result.reason}"
            )
        return result

    return (
        [
            rebuilt(positional[i] if i < len(positional) else extra, value)
            for i, value in enumerate(args)
        ],
        {
            key: rebuilt(named.get(key, keywords), value)
            for key, value in kwargs.items()
        },
    )


def _argument_shape(
    annotation: object, namespace: Mapping[str, object], seen: tuple[object, ...] = ()
) -> _ArgumentShape:
    """Where `annotation` expects records, as a tuple tree `_fitted_argument` reads.

    Kinds: ("any",), ("plain", cls), ("literal", values), ("record", cls,
    namespace), ("union", members), ("sequence", container, item), ("fixed",
    items) and ("mapping", value). Names resolve as for tool contracts, without
    importing modules or running annotation expressions.
    """
    if annotation is inspect.Signature.empty or annotation is Any:
        return ("any",)
    if annotation is None or annotation is type(None):
        return ("plain", type(None))
    if isinstance(annotation, str):
        if annotation in seen:
            return ("any",)
        try:
            node = ast.parse(annotation, mode="eval").body
        except (SyntaxError, ValueError):
            return ("any",)
        return _argument_node_shape(node, namespace, (*seen, annotation))
    origin, args = get_origin(annotation), get_args(annotation)
    if origin is Annotated:
        return _argument_shape(args[0], namespace, seen)
    if origin in (Union, UnionType):
        return ("union", tuple(_argument_shape(a, namespace, seen) for a in args))
    if origin is Literal:
        return ("literal", args)
    if origin is not None:
        variadic = origin is tuple and len(args) == 2 and args[1] is Ellipsis
        items = args[:1] if variadic else args
        return _container_shape(
            origin,
            [_argument_shape(a, namespace, seen) for a in items],
            variadic,
            namespace,
        )
    if inspect.isclass(annotation):
        if is_dataclass(annotation):
            return ("record", annotation, namespace)
        return ("plain", annotation)
    return ("any",)


def _argument_node_shape(
    node: ast.expr, namespace: Mapping[str, object], seen: tuple[object, ...]
) -> _ArgumentShape:
    """`_argument_shape` of one parsed annotation expression."""
    if isinstance(node, ast.Constant):
        if node.value is None or isinstance(node.value, str):
            return _argument_shape(node.value, namespace, seen)
        return ("any",)
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.BitOr):
        return (
            "union",
            tuple(
                _argument_node_shape(n, namespace, seen)
                for n in (node.left, node.right)
            ),
        )
    if isinstance(node, ast.Subscript):
        base = _annotation_name(node.value, namespace)
        nodes = node.slice.elts if isinstance(node.slice, ast.Tuple) else [node.slice]
        if base is Annotated and nodes:
            return _argument_node_shape(nodes[0], namespace, seen)
        if base is Literal:
            return (
                "literal",
                tuple(n.value for n in nodes if isinstance(n, ast.Constant)),
            )
        if base is Union or base is Optional:
            members = [_argument_node_shape(n, namespace, seen) for n in nodes]
            if base is Optional:
                members.append(("plain", type(None)))
            return ("union", tuple(members))
        if base is inspect.Signature.empty:
            return ("any",)
        variadic = (
            len(nodes) == 2
            and isinstance(nodes[1], ast.Constant)
            and nodes[1].value is Ellipsis
        )
        items = nodes[:1] if variadic else nodes
        return _container_shape(
            base,
            [_argument_node_shape(n, namespace, seen) for n in items],
            variadic,
            namespace,
        )
    return _argument_shape(_annotation_name(node, namespace), namespace, seen)


def _container_shape(
    base: object,
    items: Sequence[_ArgumentShape],
    variadic: bool,
    namespace: Mapping[str, object],
) -> _ArgumentShape:
    """A generic annotation's shape from its item shapes, a variadic `...` dropped."""
    actual = get_origin(base) or base
    if actual is tuple and not variadic:
        return ("fixed", tuple(items))
    if actual in (list, tuple, set, frozenset, Sequence):
        item: _ArgumentShape = items[0] if items else ("any",)
        container = list if actual is Sequence else actual
        return ("sequence", cast("_SequenceContainer", container), item)
    if actual in (dict, Mapping, _MutableMapping):
        return ("mapping", items[1] if len(items) == 2 else ("any",))
    if inspect.isclass(actual):
        if is_dataclass(actual):
            return ("record", actual, namespace)
        return ("plain", actual)
    return ("any",)


def _holds_record(shape: _ArgumentShape) -> bool:
    """Whether `shape` expects a record anywhere, so a value can need rebuilding."""
    if shape[0] == "record":
        return True
    if shape[0] == "union" or shape[0] == "fixed":
        return any(_holds_record(member) for member in shape[1])
    if shape[0] == "sequence":
        return _holds_record(shape[2])
    if shape[0] == "mapping":
        return _holds_record(shape[1])
    return False


def _rebuilt_value(shape: _ArgumentShape, value: object) -> object:
    """Return `value` with the records that `shape` expects rebuilt, or an `_Unfit`.

    Sent records become plain dicts where `shape` expects no record. One bare string
    for a sequence of strings becomes that sequence with one item. Only a shape that
    expects a record refuses a value. Any other value that does not fit stays as is,
    and the callable judges it.
    """
    if not (_holds_record(shape) or isinstance(value, str)):
        return _plain_data(value)
    result = _fitted_argument(shape, value)
    if isinstance(result, _Unfit) and not _holds_record(shape):
        return value
    return result


def _fitted_argument(shape: _ArgumentShape, value: object) -> object:
    """`value` in `shape`, or an `_Unfit` that says why not and where."""
    if shape[0] == "any":
        return _plain_data(value)
    if shape[0] == "plain":
        value = _plain_data(value)
        try:
            fits = isinstance(value, shape[1])
        except TypeError:  # Protocols and TypedDicts refuse isinstance checks.
            return value
        return value if fits else _misfit(shape, value)
    if shape[0] == "literal":
        if any(type(v) is type(value) and v == value for v in shape[1]):
            return value
        return _misfit(shape, value)
    if shape[0] == "record":
        return _rebuilt_record(shape[1], value, shape[2])
    if shape[0] == "union":
        return _fitted_member(shape, value)
    if shape[0] == "mapping":
        sent = _sent_record(value)
        if sent is not None:
            value = sent[1]
        if not isinstance(value, Mapping):
            return _misfit(shape, value)
        if not _holds_record(shape):
            return _plain_data(value)
        result = {}
        for key, item in value.items():
            fitted = _rebuilt_value(shape[1], item)
            if isinstance(fitted, _Unfit):
                # A key is caller data: the path names the entry, not the key.
                return fitted.at("[*]")
            result[key] = fitted
        return result
    if shape[0] == "sequence" and isinstance(value, str):
        # A string is a sequence of its characters; the caller named one item. An
        # item of any type also takes the whole string, so it stays as it is.
        if shape[2] in (("any",), ("plain", object)):
            return _misfit(shape, value)
        item = _fitted_argument(shape[2], value)
        return item if isinstance(item, _Unfit) else shape[1]((item,))
    if not isinstance(value, (list, tuple)):
        return _misfit(shape, value)
    if shape[0] == "fixed" and len(value) != len(shape[1]):
        return _Unfit(f"expected {_shape_label(shape)}, got {len(value)} items")
    if not _holds_record(shape):
        return _plain_data(value)
    item_shapes = shape[1] if shape[0] == "fixed" else [shape[2]] * len(value)
    items = []
    for index, (item_shape, item) in enumerate(zip(item_shapes, value, strict=True)):
        fitted = _rebuilt_value(item_shape, item)
        if isinstance(fitted, _Unfit):
            return fitted.at(f"[{index}]")
        items.append(fitted)
    if shape[0] == "fixed":
        return tuple(items)
    try:
        return shape[1](items)
    except TypeError:  # A set cannot hold unhashable records.
        return items


def _fitted_member(
    shape: tuple[Literal["union"], tuple[_ArgumentShape, ...]], value: object
) -> object:
    """The member of union `shape` that takes `value`, or an `_Unfit`.

    The class name of a sent record selects the record member of that name. Else
    the record members whose fields the value carries are its candidates. Two
    candidates are ambiguous, because the value cannot say which record it is
    (Blockether/vis#427). Otherwise the first fitting member in declared order
    wins, and a string prefers a member that takes it as it is.
    """
    members = _union_members(shape)
    records = [member for member in members if member[0] == "record"]
    sent = _sent_record(value)
    if sent is not None:
        named = [member for member in records if member[1].__name__ == sent[0]]
        if len(named) == 1:
            return _fitted_argument(named[0], value)
    data = sent[1] if sent is not None else value
    candidates = [
        member
        for member in records
        if isinstance(data, Mapping) and _record_misfit(member[1], data) is None
    ]
    if len(candidates) > 1:
        names = " and ".join(_shape_label(member) for member in candidates)
        return _Unfit(
            f"{_value_label(value)} fits {names}; pass a record of one of them"
        )
    if isinstance(value, str):
        # A member that takes the string as it is wins over one that wraps it.
        members = sorted(members, key=lambda member: member[0] == "sequence")
    deeper = None
    for member in members:
        result = _fitted_argument(member, value)
        if not isinstance(result, _Unfit):
            return result
        if candidates and member is candidates[0]:
            deeper = result
    return deeper or _misfit(shape, value)


def _union_members(
    shape: tuple[Literal["union"], tuple[_ArgumentShape, ...]],
) -> list[_ArgumentShape]:
    """The members of union `shape` in declared order, nested unions flattened.

    `A | B | None` parses as `(A | B) | None`, which still declares three members.
    """
    return [
        item
        for member in shape[1]
        for item in (_union_members(member) if member[0] == "union" else [member])
    ]


def _record_misfit(cls: type, value: Mapping[object, object]) -> str | None:
    """Why the keys of mapping `value` do not fit record `cls`, or None.

    The mapping may leave out fields with defaults and may carry `init=False`
    fields and public properties, which the record computes itself.
    """
    declared = {f.name: f for f in fields(cls)}
    known = declared.keys() | set(_derived_names(cls))
    missing = [
        f.name
        for f in declared.values()
        if f.init
        and f.name not in value
        and f.default is MISSING
        and f.default_factory is MISSING
    ]
    unknown = sorted(
        str(key) for key in value if not (isinstance(key, str) and key in known)
    )
    reasons = []
    if missing:
        reasons.append("missing fields " + ", ".join(missing))
    if unknown:
        reasons.append("unknown fields " + ", ".join(unknown))
    return "; ".join(reasons) or None


def _rebuilt_record(
    cls: type, value: object, namespace: Mapping[str, object]
) -> object:
    """A `cls` record from its sent fields, or an `_Unfit` that says why not.

    The fields come as a mapping, or as a sent record of any class name: a record
    parameter takes every record whose fields fit it. Nested records rebuild from
    the annotations of their fields. Constructor errors propagate: they are the
    record's own validation.
    """
    if isinstance(value, cls):
        return value
    sent = _sent_record(value)
    data = sent[1] if sent is not None else value
    if not isinstance(data, Mapping):
        return _misfit(("record", cls, namespace), value)
    misfit = _record_misfit(cls, data)
    if misfit is not None:
        return _Unfit(
            f"expected {_type_label(cls)}, got {_value_label(value)} with {misfit}"
        )
    module = sys.modules.get(cls.__module__)
    scope = getattr(module, "__dict__", None) or {}
    # An extension file's module may be missing or replaced: use the tool's globals.
    if scope.get(cls.__name__) is not cls:
        scope = namespace
    built = {}
    for f in fields(cls):
        if f.init and f.name in data:
            item = _rebuilt_value(_argument_shape(f.type, scope), data[f.name])
            if isinstance(item, _Unfit):
                return item.at(f".{f.name}")
            built[f.name] = item
    return cls(**built)


class _SignatureSource(str):
    """Inert source that `inspect.Signature` prints as written, not quoted."""

    __slots__ = ()

    def __repr__(self) -> str:
        return str.__str__(self)


def _contract_type_source(spec: _ContractType) -> str:
    """The annotation `spec` reads as in a signature: source text that a sandbox can
    read statically. Builtins, typing forms and generic origins keep their names. Every
    other name is quoted as a forward reference that is never evaluated."""
    arguments = spec.get("arguments", [])
    if spec["kind"] == "literal":
        return (
            "Literal["
            + ", ".join(repr(value) for value in spec.get("values", ()))
            + "]"
        )
    if spec["kind"] == "union":
        return " | ".join(_contract_type_source(a) for a in arguments)
    if arguments:
        return (
            spec["name"]
            + "["
            + ", ".join(_contract_type_source(a) for a in arguments)
            + (", ..." if spec.get("variadic") else "")
            + "]"
        )
    if spec["kind"] in ("any", "null", "scalar"):
        return spec["name"]
    return repr(spec["name"])


def _contract_type_text(
    spec: _ContractType, record_name: Callable[[_ContractType], str] | None = None
) -> str:
    arguments = spec.get("arguments", [])
    if spec["kind"] in ("unresolved", "opaque"):
        return f"{spec['name']} ({spec['kind']})"
    if spec["kind"] == "literal":
        return (
            "Literal["
            + ", ".join(repr(value) for value in spec.get("values", ()))
            + "]"
        )
    if spec["kind"] == "union":
        return " | ".join(_contract_type_text(a, record_name) for a in arguments)
    if arguments:
        return (
            spec["name"]
            + "["
            + ", ".join(_contract_type_text(a, record_name) for a in arguments)
            + (", ..." if spec.get("variadic") else "")
            + "]"
        )
    if spec["kind"] == "record" and record_name:
        return record_name(spec)
    return spec["name"]


def _contract_models_match(left: object, right: object) -> bool:
    """Compare portable model shapes across recursive expansion and use-site notes."""
    if isinstance(left, dict) and isinstance(right, dict):
        kinds = {left.get("kind"), right.get("kind")}
        if kinds <= {"record", "reference"}:
            return left["name"] == right["name"] and (
                "reference" in kinds
                or (
                    left.get("sequence_field") == right.get("sequence_field")
                    and _contract_models_match(left["fields"], right["fields"])
                )
            )
        return left.keys() == right.keys() and all(
            _contract_models_match(value, right[key]) for key, value in left.items()
        )
    if isinstance(left, list) and isinstance(right, list):
        return len(left) == len(right) and all(
            _contract_models_match(a, b) for a, b in zip(left, right, strict=True)
        )
    return left == right


def _contract_model_docs(contract: _CallableContract) -> list[str]:
    """Render shared models breadth-first within a fixed generated-schema budget."""
    models = []

    def record_name(spec: _ContractType) -> str:
        for name, model in models:
            if _contract_models_match(spec, model):
                return name
        name = spec["name"]
        count = sum(model["name"] == name for _, model in models)
        label = f"{name} [{count + 1}]" if count else name
        models.append((label, spec))
        return label

    for item in contract["parameters"]:
        _contract_type_text(item["type"], record_name)
    _contract_type_text(contract["returns"], record_name)
    if not models:
        return []

    def model_lines() -> Iterator[str]:
        # Resolving a field queues its models, rather than expanding them in place.
        for index, (name, model) in enumerate(models):
            if index:
                yield ""
            yield name + ":"
            if model.get("description"):
                yield model["description"]
            if model.get("sequence_field"):
                yield (
                    f"Sequence over {model['sequence_field']}: iteration, len(), truth testing, "
                    "integer indexing and slicing; string keys read fields."
                )
            for item in model.get("fields", ()):
                typ = item["type"]
                note = typ.get("description", "")
                yield f"- {item['name']}: {_contract_type_text(typ, record_name)}" + (
                    f" — {note}" if note else ""
                )

    budget = 2048
    lines = ["Model schemas:"]
    size = len(lines[0])
    notice = f"Schema abbreviated ({budget}-character budget). Full metadata: "
    target = f"{contract['name']}.contract"
    suffix = (
        " (dictionary, not a doc topic). Traverse/filter ['parameters'] or ['returns'] "
        "in Python; print only matching leaf fields, never whole branches."
    )
    if size + len(notice) + len(target) + len(suffix) + 1 > budget:
        target = "the callable's .contract"
    notice += target + suffix
    for line in model_lines():
        if size + len(line) + 1 > budget:
            while size + len(notice) + 1 > budget:
                size -= len(lines.pop()) + 1
            lines.append(notice)
            break
        lines.append(line)
        size += len(line) + 1
    return ["", *lines]


def _contract_doc(contract: _CallableContract) -> str:
    lines = [contract["description"], "", "Effect: " + contract["tag"]]
    if contract["parameters"]:
        lines.extend(["", "Parameters:"])
    for item in contract["parameters"]:
        typ = item["type"]
        note = typ.get("description", "")
        lines.append(
            f"- {item['name']}: {_contract_type_text(typ)}"
            + (f" — {note}" if note else "")
            + f" ({item['kind']}; "
            + (
                "required"
                if item["required"]
                else "default " + item["default_source"]
                if item["default_source"] is not None
                else "default omitted"
                if item["has_default"]
                else "variadic"
            )
            + ")"
        )
    result = contract["returns"]
    lines.extend(["", "Returns: " + _contract_type_text(result)])
    if description := result.get("description"):
        lines.append(description)
    returned_types = [result]
    for typ in returned_types:
        returned_types.extend(typ.get("arguments", []))
    if any(
        typ["kind"] == "generic" and typ["name"] == "tuple" for typ in returned_types
    ):
        lines.append(
            "Sandbox sequences are list-like, not Python tuples; use len(), indexing or iteration."
        )
    lines.extend(_contract_model_docs(contract))
    return "\n".join(lines)


def _symbol_spec(
    fn: Callable[..., object],
    name: str | None,
    tag: str,
    is_hidden: bool,
    activity: Activity | None = None,
    *,
    qualified_name: str | None = None,
    render_activity: Callable[..., Any] = activity_call,
    describe_activity: Callable[..., Any] = activity_spec,
) -> _SymbolSpec:
    if not callable(fn):
        raise ValueError("vis.Symbol(fn, ...) requires a callable")
    public_name = name or fn.__name__
    if (
        not isinstance(public_name, str)
        or not public_name.isidentifier()
        or public_name.startswith("_")
    ):
        raise ValueError(
            f"vis.Symbol name must be a public Python identifier, got {public_name!r}"
        )
    if names := _symbol_tag_names(tag):
        raise ValueError(f"vis.Symbol tag must be one of {names}, got {tag!r}")
    doc = inspect.getdoc(fn)
    if not doc or not doc.strip():
        raise ValueError(
            "vis.Symbol: {} needs a docstring - it becomes the model-facing doc()".format(
                getattr(fn, "__name__", "?")
            )
        )
    contract = _callable_contract(fn, qualified_name or public_name, tag, doc)
    params = [
        p["name"]
        for p in contract["parameters"]
        if p["kind"] in ("positional_only", "positional_or_keyword")
    ]
    varargs = any(p["kind"] == "var_positional" for p in contract["parameters"])
    spec: _SymbolSpec = {
        "marker": "symbol",
        "fn": render_activity(fn, activity),
        "name": public_name,
        "tag": tag,
        "hidden": bool(is_hidden),
        "doc": _contract_doc(contract),
        "contract": contract,
        "params": params,
        "varargs": varargs,
    }
    if activity is not None:
        spec["activity"] = describe_activity(activity)
    return spec


def _public_members(obj: object) -> list[tuple[str, object, object | None]]:
    """Return public attributes without invoking any descriptor."""
    from ._declare import _method_function

    candidates = {}
    for cls in reversed(type(obj).__mro__):
        for name, raw in vars(cls).items():
            if name.startswith("_"):
                continue
            declared = _method_function(raw)
            candidates[name] = (
                "method" if inspect.isroutine(declared) else "value",
                declared,
            )
    try:
        own = vars(obj)
    except TypeError:
        own = {}
    for name, value in own.items():
        if not name.startswith("_"):
            candidates[name] = ("value", value)
    rows = []
    for name, (kind, raw) in candidates.items():
        if kind == "method":
            rows.append((name, getattr(obj, name), raw))
        elif callable(raw):
            rows.append((name, raw, raw))
        else:
            rows.append((name, raw, None))
    return rows


def _is_namespace_object(value: object) -> bool:
    return (
        value is not None
        and type(value).__module__ != "builtins"
        and not inspect.ismodule(value)
        and not inspect.isclass(value)
        and not callable(value)
    )


def _object_symbol_specs(
    obj: object,
    path: str,
    tag: str,
    is_hidden: bool,
    seen: dict[int, str],
    method_metadata: Mapping[int, tuple[Any, SymbolTag, bool, Activity | None]]
    | None = None,
    *,
    render_activity: Callable[..., Any],
    describe_activity: Callable[..., Any],
) -> list[_SymbolSpec]:
    object_id = id(obj)
    previous = seen.get(object_id)
    if previous is not None:
        raise ValueError(
            f"vis.Symbol(object, ...): public attribute {path!r} repeats the object "
            f"already exposed at {previous!r}; cycles and repeated references are not "
            "supported"
        )
    seen[object_id] = path
    specs = []
    for member_name, value, declared in _public_members(obj):
        member_path = f"{path}.{member_name}"
        if callable(value):
            raw = declared if callable(declared) else value
            target = (
                inspect.unwrap(raw, stop=lambda fn: id(fn) in method_metadata)
                if method_metadata
                else raw
            )
            override = method_metadata.get(id(target)) if method_metadata else None
            if override is None:
                method_tag = getattr(raw, "__vis_symbol_tag__", tag)
                method_hidden = getattr(raw, "__vis_symbol_hidden__", is_hidden)
                method_activity = getattr(raw, "__vis_symbol_activity__", None)
            else:
                _, method_tag, method_hidden, method_activity = override
            spec = _symbol_spec(
                value,
                member_name,
                method_tag,
                method_hidden,
                method_activity,
                qualified_name=member_path,
                render_activity=render_activity,
                describe_activity=describe_activity,
            )
            spec["name"] = member_path.split(".", 1)[1]
            specs.append(spec)
        elif _is_namespace_object(value):
            specs.extend(
                _object_symbol_specs(
                    value,
                    member_path,
                    tag,
                    is_hidden,
                    seen,
                    method_metadata,
                    render_activity=render_activity,
                    describe_activity=describe_activity,
                )
            )
        else:
            raise ValueError(
                f"vis.Symbol(object, ...): public attribute {member_path!r} has unsupported "
                f"value of type {type(value).__name__}; expose callable methods, nest a "
                "capability object, or make the attribute private"
            )
    return specs


@dataclass(frozen=True, slots=True)
class Symbol:
    """Expose a function or an object's public methods as typed tools.

    Args:
        fn: Function, or an object whose public methods form a namespace.
        name: Override the function name. Required for objects, and must then be
            a public Python identifier.
        tag: Default operation classification, one of the `method` tags.
        is_hidden: Hide the symbol from discovery without removing the callable.
        detachable: Permit the host to release a sandbox wait without stopping
            this tool. The default is True.
        activity: Human-facing presentation for a function. Declare one on every
            exported callable. For an object, leave this unset and put an Activity
            on every exported `method` instead.

    Construction validates the declaration and derives its `contract` without
    calling the function or starting Vis. Function docstrings and type annotations
    become tool documentation, not runtime argument validation. Export narrow
    objects: public methods and nested namespace objects are traversed, not just
    methods bearing the decorator.

    Raises:
        ValueError: A callable lacks a docstring, or the name, operation tag,
            Activity placement or namespace is invalid, including cycles and
            repeated object references.
        TypeError: A declaration field has an unsupported type.
    """

    fn: Callable[..., Any] | object
    name: str | None = None
    tag: SymbolTag = "observation"
    is_hidden: bool = False
    activity: Activity | None = None
    detachable: bool = True
    _method_metadata: (
        Mapping[int, tuple[Any, SymbolTag, bool, Activity | None]] | None
    ) = field(default=None, kw_only=True, repr=False, compare=False)

    _render_activity: ClassVar[Callable[..., Any]] = staticmethod(activity_call)
    _describe_activity: ClassVar[Callable[..., Any]] = staticmethod(activity_spec)

    def __post_init__(self) -> None:
        if type(self.detachable) is not bool:
            raise TypeError("vis.Symbol detachable must be a boolean")
        if type(self.is_hidden) is not bool:
            raise TypeError("vis.Symbol is_hidden must be a boolean")
        self._spec()  # Pure validation; extension registration installs adapters.

    @property
    def contract(self) -> dict[str, Any]:
        """Fresh portable tool description, including literal defaults but no host access.

        Namespace members carry their full public names. Strings in Annotated describe
        meaning. Unresolved annotations remain explicit and are never evaluated. This is
        documentation, not runtime argument or result validation.
        """
        spec = self._spec()
        if spec["marker"] == "namespace":
            return {
                "version": 1,
                "name": spec["name"],
                "members": [item["contract"] for item in spec["methods"]],
            }
        return cast("dict[str, Any]", spec["contract"])

    def _spec(self) -> _SymbolSpec | _NamespaceSpec:
        if inspect.isroutine(self.fn):
            spec = _symbol_spec(
                self.fn,
                self.name,
                self.tag,
                self.is_hidden,
                self.activity,
                render_activity=self._render_activity,
                describe_activity=self._describe_activity,
            )
            spec["detachable"] = self.detachable
            return spec
        if names := _symbol_tag_names(self.tag):
            raise ValueError(f"vis.Symbol tag must be one of {names}")
        if self.activity is not None:
            raise ValueError(
                "declare object Activity on each vis.extension.method(), not its namespace"
            )
        if (
            not self.name
            or not isinstance(self.name, str)
            or not self.name.isidentifier()
            or self.name.startswith("_")
        ):
            raise ValueError(
                "vis.Symbol(object, ...) requires name=<public Python identifier>"
            )
        methods = _object_symbol_specs(
            self.fn,
            self.name,
            self.tag,
            self.is_hidden,
            {},
            self._method_metadata,
            render_activity=self._render_activity,
            describe_activity=self._describe_activity,
        )
        if not methods:
            raise ValueError(
                "vis.Symbol(object, ...) requires at least one public method"
            )
        return {
            "marker": "namespace",
            "name": self.name,
            "methods": [
                cast("_SymbolSpec", dict(method, detachable=self.detachable))
                for method in methods
            ],
        }


@dataclass(frozen=True, slots=True)
class SlashCommand:
    """A user-facing slash command, not a model-facing tool."""

    name: str
    run: Callable[..., Any]
    doc: str | None = None
    usage: str | None = None
    saveable: bool = False

    def __post_init__(self) -> None:
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("vis.SlashCommand requires name=<non-empty string>")
        if not callable(self.run):
            raise ValueError("vis.SlashCommand requires a callable run")
        for name in ("doc", "usage"):
            if getattr(self, name) is not None and not isinstance(
                getattr(self, name), str
            ):
                raise TypeError(f"vis.SlashCommand {name} must be text")
        if not isinstance(self.saveable, bool):
            raise TypeError("vis.SlashCommand saveable must be a bool")

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "slash",
            "name": self.name,
            "run": self.run,
            "doc": self.doc,
            "usage": self.usage,
            "saveable": self.saveable,
        }


def _automation_rules() -> _AutomationRules:
    from blockether.vis import _contracts

    source = _contracts.schema("automations")
    defs = source["$defs"]
    kinds = [
        defs[ref["$ref"].rsplit("/", 1)[1]]["properties"]["kind"]["const"]
        for ref in defs["trigger"]["oneOf"]
    ]
    sessions = [
        defs[name]["properties"]["mode"]["const"]
        for name in ("temporary_target", "persistent_target")
    ]
    return {
        "key": defs["extension_automation_key"]["pattern"],
        "kinds": [kind for kind in kinds if kind != "webhook"],
        "sessions": sessions,
        "triggers": source["x-vis-limits"]["triggers"],
        "name": defs["name"]["maxLength"],
        "doc": defs["prompt"]["maxLength"],
    }


@dataclass(frozen=True, slots=True, kw_only=True)
class Automation:
    """A scheduled run that calls a function of the extension and no model.

    Args:
        key: The stable key of the automation in its extension, such as
            `iceberg-sync`. Lower case letters, digits, `.`, `_` and `-`, at most
            64 characters. The extension, the key and the project root identify one
            automation, so its run history stays when the extension loads again.
        run: The function that a run calls. It receives a dict with `automation`
            (`id`, `name`, `key`), `run` (`id`, `trigger_kind`, `request`),
            `session_id`, `session_root` and `project_root`. It returns None for
            a silent run, a text, `vis.slash.ok(...)` or `vis.slash.error(...)`. An exception
            fails the run.
        triggers: One to eight `cron`, `every` or `once` triggers, as the
            automations contract gives them.
        name: The name that clients show. The default is `key`.
        doc: What the run does. Clients show it as the task. The default is the
            docstring of `run`. It must not be blank.
        session: `temporary` starts a new session for each run and deletes it
            after the run. `persistent` keeps one session for all runs.
        push: Send a push notification when a run completes.
        enabled: The state at the first load. Later loads keep the state that a
            person set, for example a pause.

    Raises:
        ValueError: A field breaks these rules.
    """

    key: str
    run: Callable[..., Any]
    triggers: Sequence[Mapping[str, Any]]
    name: str | None = None
    doc: str | None = None
    session: str = "temporary"
    push: bool = True
    enabled: bool = True

    def __post_init__(self) -> None:
        from blockether.vis import _contracts

        rules = _automation_rules()
        if not isinstance(self.key, str) or not re.fullmatch(rules["key"], self.key):
            raise ValueError(
                f"vis.Automation key must match {rules['key']}, such as 'daily-sync'"
            )
        if not callable(self.run):
            raise ValueError(f"vis.Automation {self.key}: run must be callable")
        name = self.key if self.name is None else self.name
        if not isinstance(name, str) or not name.strip() or len(name) > rules["name"]:
            raise ValueError(
                f"vis.Automation {self.key}: name must be nonblank text of at most "
                f"{rules['name']} characters"
            )
        doc = inspect.getdoc(self.run) if self.doc is None else self.doc
        if not isinstance(doc, str) or not doc.strip() or len(doc) > rules["doc"]:
            raise ValueError(
                f"vis.Automation {self.key}: give doc=<text> or a docstring on run, "
                f"nonblank and at most {rules['doc']} characters"
            )
        if self.session not in rules["sessions"]:
            raise ValueError(
                f"vis.Automation {self.key}: session must be one of "
                + ", ".join(rules["sessions"])
            )
        for field_name in ("push", "enabled"):
            if not isinstance(getattr(self, field_name), bool):
                raise ValueError(
                    f"vis.Automation {self.key}: {field_name} must be a bool"
                )
        triggers = self.triggers
        if (
            not isinstance(triggers, (list, tuple))
            or not 1 <= len(triggers) <= rules["triggers"]
        ):
            raise ValueError(
                f"vis.Automation {self.key}: give 1 to {rules['triggers']} triggers"
            )
        for trigger in triggers:
            kind = trigger.get("kind") if isinstance(trigger, Mapping) else None
            if kind not in rules["kinds"]:
                raise ValueError(
                    f"vis.Automation {self.key}: a trigger kind must be one of "
                    + ", ".join(rules["kinds"])
                )
            found = _contracts.problems("automations", f"{kind}_trigger", dict(trigger))
            if found:
                raise ValueError(
                    f"vis.Automation {self.key}: {kind} trigger: " + " ".join(found)
                )
        object.__setattr__(self, "triggers", tuple(dict(t) for t in triggers))
        object.__setattr__(self, "name", name)
        object.__setattr__(self, "doc", doc)

    def _spec(self) -> dict[str, object]:
        return {
            "key": self.key,
            "name": self.name,
            "doc": self.doc,
            "triggers": [dict(trigger) for trigger in self.triggers],
            "run": self.run,
            "session": self.session,
            "push": self.push,
            "enabled": self.enabled,
        }


def _keybinding_rules() -> _KeybindingRules:
    from blockether.vis import _contracts

    return _contracts.definition("gateway", "keybinding")["properties"]


@dataclass(frozen=True, slots=True)
class Keybinding:
    """A TUI key binding: C-x, a group key and this key run a command, a verb or a function.

    Args:
        key: One printable ASCII character from `!` to `~`.
        command: A slash command line that starts with `/`. The TUI runs it as if
            the person typed it and pressed Enter. Give it with `label`.
        action: A built-in TUI verb id in kebab case, such as `new-session`. The
            verb moves to `key`.
        label: The key menu and palette label. Required with `command` and `run`.
        group: The C-x group of the key. A built-in group name, such as `Session`,
            places the key there, in any case. A command or run binding without a
            group uses `Extensions` (C-x e). Any other name makes a group of its
            own under C-x e, opened by the first free letter of the name. An
            action binding without a group stays in the group of its verb.
        run: A function that the gateway calls when the person presses the key.
            It adds no turn to the transcript. It receives a dict with `key`,
            `group`, `channel`, `session_id`, `session_root` and `project_root`.
            It returns None, a text, `vis.slash.ok(...)` or `vis.slash.error(...)`, and the TUI
            shows the title. Call `vis.notify.info(...)` in it to tell every client of
            the session.

    Give exactly one of `command`, `action` and `run`.

    Raises:
        ValueError: A field breaks these rules.
    """

    key: str
    command: str | None = None
    action: str | None = None
    label: str | None = None
    group: str | None = None
    run: Callable[..., Any] | None = None

    def __post_init__(self) -> None:
        rules = _keybinding_rules()
        if not isinstance(self.key, str) or not re.fullmatch(
            rules["key"]["pattern"], self.key
        ):
            raise ValueError(
                "vis.Keybinding key must be one printable ASCII character from ! to ~"
            )
        if [self.command, self.action, self.run].count(None) != 2:
            raise ValueError(
                "vis.Keybinding requires exactly one of command=..., action=... "
                "and run=..."
            )
        if self.run is not None:
            if not callable(self.run):
                raise ValueError("vis.Keybinding run must be callable")
            if self.label is None:
                raise ValueError("vis.Keybinding requires label=... with run=...")
        if self.command is not None:
            limit = rules["command"]["maxLength"]
            if (
                not isinstance(self.command, str)
                or not re.match(rules["command"]["pattern"], self.command)
                or len(self.command) < rules["command"]["minLength"]
                or len(self.command) > limit
            ):
                raise ValueError(
                    "vis.Keybinding command must be a slash command line that starts "
                    f"with '/', at most {limit} characters"
                )
            if self.label is None:
                raise ValueError("vis.Keybinding requires label=... with command=...")
        if self.action is not None and (
            not isinstance(self.action, str)
            or not re.fullmatch(rules["action"]["pattern"], self.action)
            or len(self.action) > rules["action"]["maxLength"]
        ):
            raise ValueError(
                "vis.Keybinding action must be a TUI verb id in kebab case, "
                "such as new-session"
            )
        for name in ("label", "group"):
            value = getattr(self, name)
            limit = rules[name]["maxLength"]
            if value is not None and (
                not isinstance(value, str) or not value.strip() or len(value) > limit
            ):
                raise ValueError(
                    f"vis.Keybinding {name} must be nonblank text of at most "
                    f"{limit} characters"
                )

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "keybinding",
            **{
                name: getattr(self, name)
                for name in ("key", "command", "action", "label", "group", "run")
                if getattr(self, name) is not None
            },
        }


@dataclass(frozen=True, slots=True)
class SessionApp:
    """An app that each session lists before the extension runs in that session.

    The session shows the title and the icon at once. When the person opens the
    app, Vis starts the Python of the session and calls `open`. `open` then opens
    the real app with `View.open(...)`, and that app takes the place of the
    listed one.

    Args:
        key: A short nonblank name of the app, unique in the extension.
        title: The title that the session shows.
        open: A function at module level. It receives a dict with `key`,
            `view_id`, `session_id`, `session_root` and `project_root`.
        icon: An app icon name, as for `View.open(...)`.
        surfaces: Where the app shows, as for `View.open(...)`. Give the
            same value to the real app. The `key` names the settings of the
            person: give the real app `settings_name=key` to share them.
        roles: The agent roles of the sessions that list the app, for example
            `("leader",)`. None lists it in every session.

    Raises:
        ValueError: A text is blank, the icon is unknown, or `roles` is empty
            or names an unknown role.
        TypeError: `open` is not a function at module level, or `surfaces` is
            wrong.
    """

    key: str
    title: str
    open: Callable[..., Any]
    icon: str | None = None
    surfaces: Mapping[str, Any] | None = None
    roles: Sequence[str] | None = None

    def __post_init__(self) -> None:
        for name in ("key", "title"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"vis.SessionApp {name} must be nonblank text")
        _app_hook_ref("vis.SessionApp open", self.open)
        if self.icon is not None:
            from blockether.vis import _contracts

            icons = _contracts.definition("view", "app_icon")["enum"]
            if self.icon not in icons:
                raise ValueError(
                    "vis.SessionApp icon must be one of " + ", ".join(icons)
                )
        if self.surfaces is not None:
            from blockether.vis import _contracts

            rules = _contracts.definition("view", "app_surfaces")["properties"]
            if not isinstance(self.surfaces, dict) or set(self.surfaces) - rules.keys():
                raise TypeError("vis.SessionApp surfaces must map inline and session")
            for key, value in self.surfaces.items():
                rule = rules[key]
                if rule.get("type") == "boolean" and not isinstance(value, bool):
                    raise TypeError(f"vis.SessionApp surfaces {key} must be Boolean")
                if "enum" in rule and value not in rule["enum"]:
                    raise TypeError(f"vis.SessionApp surfaces {key} is not valid")
            object.__setattr__(self, "surfaces", dict(self.surfaces))
        if self.roles is not None:
            from blockether.vis import _contracts

            known = _contracts.definition("gateway", "session_agent")["properties"][
                "role"
            ]["enum"]
            roles = (self.roles,) if isinstance(self.roles, str) else tuple(self.roles)
            if not roles or any(role not in known for role in roles):
                raise ValueError(
                    "vis.SessionApp roles must name one or more of " + ", ".join(known)
                )
            object.__setattr__(self, "roles", tuple(dict.fromkeys(roles)))

    def _spec(self) -> dict[str, JSONValue]:
        return {
            "marker": "session_app",
            "key": self.key,
            "title": self.title,
            "open": _app_hook_ref("vis.SessionApp open", self.open),
            **({} if self.icon is None else {"icon": self.icon}),
            **({} if self.surfaces is None else {"surfaces": dict(self.surfaces)}),
            **({} if self.roles is None else {"roles": list(self.roles)}),
        }


@dataclass(frozen=True, slots=True)
class GlobalApp:
    """An app of no session that the clients list before it opens.

    The Companion header shows its icon, and the TUI lists it under `C-x b o`.
    Both show the title and the icon at once. When the person opens the
    app, Vis calls `open` in the extension, outside each session. `open` then
    opens the real app with `View.open(ui.app(..., scope="global",
    key=key))`, and that app takes the place of the listed one. Give the real app
    an `on_reload` hook, so the app connects again after a reload or a restart.

    Args:
        key: A short nonblank name of the app, unique in the extension.
        title: The title that the button shows.
        open: A function at module level. It receives a dict with `key` and
            `view_id`.
        icon: An app icon name, as for `View.open(...)`.

    Raises:
        ValueError: A text is blank or the icon is unknown.
        TypeError: `open` is not a function at module level.
    """

    key: str
    title: str
    open: Callable[..., Any]
    icon: str | None = None

    def __post_init__(self) -> None:
        for name in ("key", "title"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"vis.GlobalApp {name} must be nonblank text")
        _app_hook_ref("vis.GlobalApp open", self.open)
        if self.icon is not None:
            from blockether.vis import _contracts

            icons = _contracts.definition("view", "app_icon")["enum"]
            if self.icon not in icons:
                raise ValueError(
                    "vis.GlobalApp icon must be one of " + ", ".join(icons)
                )

    def _spec(self) -> dict[str, JSONValue]:
        return {
            "marker": "global_app",
            "key": self.key,
            "title": self.title,
            "open": _app_hook_ref("vis.GlobalApp open", self.open),
            **({} if self.icon is None else {"icon": self.icon}),
        }


GATE_OPS = ("fs_access",)


@dataclass(frozen=True, slots=True)
class OpHook:
    """An operation observer or a fail-closed gate. Never mix both kinds in one hook."""

    ops: Sequence[str]
    fn: Callable[..., Any]
    phase: Literal["before", "after"] = "before"
    is_async: bool = False

    def __post_init__(self) -> None:
        if self.phase not in ("before", "after"):
            raise ValueError("vis.OpHook phase must be before or after")
        if not callable(self.fn):
            raise ValueError("vis.OpHook requires a callable fn")
        if (
            not isinstance(self.ops, (tuple, list))
            or not self.ops
            or not all(isinstance(op, str) and op.strip() for op in self.ops)
        ):
            raise ValueError("vis.OpHook requires a non-empty ops list")
        gates = [op for op in self.ops if op in GATE_OPS]
        if gates and len(gates) != len(self.ops):
            raise ValueError(
                "vis.OpHook: a gate cannot share a hook with ordinary operations"
            )
        if not isinstance(self.is_async, bool):
            raise ValueError("vis.OpHook is_async must be a bool")
        if gates and self.is_async:
            raise ValueError("vis.OpHook: a gate cannot run asynchronously")
        if gates and self.phase != "before":
            raise ValueError("vis.OpHook: a gate is asked before the operation runs")
        object.__setattr__(self, "ops", tuple(self.ops))

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "op_hook",
            "ops": list(self.ops),
            "fn": self.fn,
            "phase": self.phase,
            "is_async": self.is_async,
        }


@dataclass(frozen=True, slots=True)
class NetworkFilter:
    """Request/response policy at the host's network-filter boundary."""

    fn: Callable[..., Any]

    def __post_init__(self) -> None:
        if not callable(self.fn):
            raise ValueError("vis.NetworkFilter requires a callable")

    def _spec(self) -> dict[str, str | Callable[..., object]]:
        return {"marker": "network_filter", "fn": self.fn}


@dataclass(frozen=True, slots=True)
class Grant:
    """Filesystem access that this extension's own jailed child processes need.

    A toolchain often lives outside the session root: a JDK, a package cache or a
    launcher. Declare each path once. The host checks every grant at registration.
    It adds the grant only to the children that this extension starts with `Shell(..., is_jailed=True)`. The
    model's `bash` or `powershell` tool never receives it, and the jail deny rules still win.

    Args:
        path: Absolute path, or a path that starts with `~`.
        mode: `"read"` to read and run files, or `"read_write"` for a cache that
            the tool also writes.
        reason: Short text that tells people why the extension needs the path.

    Raises:
        ValueError: The path or reason is blank, or the mode is unknown.
    """

    path: str | PathLike[str]
    mode: Literal["read", "read_write"] = "read"
    reason: str = field(kw_only=True)

    def __post_init__(self) -> None:
        path = os.fspath(self.path) if isinstance(self.path, PathLike) else self.path
        if not isinstance(path, str) or not path.strip():
            raise ValueError("vis.Grant requires path=<non-empty string>")
        object.__setattr__(self, "path", path)
        if self.mode not in ("read", "read_write"):
            raise ValueError('vis.Grant mode must be "read" or "read_write"')
        if not isinstance(self.reason, str) or not self.reason.strip():
            raise ValueError("vis.Grant requires reason=<non-empty string>")

    def _spec(self) -> dict[str, str | PathLike[str]]:
        return {
            "marker": "grant",
            "path": self.path,
            "mode": self.mode,
            "reason": self.reason,
        }


def _require_sync(callback: object, name: str) -> None:
    call = inspect.getattr_static(type(callback), "__call__", None)
    if not callable(callback) or any(
        inspect.iscoroutinefunction(fn) or inspect.isasyncgenfunction(fn)
        for fn in (callback, call)
    ):
        raise TypeError(f"{name} needs a synchronous function")


def _app_hook_part(scope: Mapping[str, object], qualname: str) -> object:
    """The value that dotted `qualname` names in namespace `scope`."""
    first, *rest = qualname.split(".")
    value = scope[first]
    for part in rest:
        value = getattr(value, part)
    return value


def _app_hook_ref(
    name: str,
    fn: Callable[..., object],
) -> str:
    """The name that finds app hook `fn` again after a reload ended this process.

    The name is `module:qualname`. The module is empty for a function of the
    extension file: the module name of that file changes with each load, so its
    namespace finds the name.
    """
    from . import _binding, _extension_bindings

    _require_sync(fn, name)
    binding = _binding.current.get()
    package = _extension_bindings.current.get() or getattr(
        getattr(binding, "extension", None), "_package", None
    )
    if package is not None:
        for ref, callback in package.app_hooks.items():
            if callback is fn:
                return ref
        raise TypeError(f"{name} must bind a declared app action in vis-extension.json")
    qualname = getattr(fn, "__qualname__", None) or ""
    scope = getattr(fn, "__globals__", None)
    found = None
    if isinstance(scope, dict) and qualname and "<" not in qualname:
        try:
            found = _app_hook_part(scope, qualname)
        except (KeyError, AttributeError):
            found = None
    if not isinstance(scope, dict) or found is not fn:
        raise TypeError(
            f"{name} must be a function at module level: after a reload, Vis "
            "finds it by its name in the new code"
        )
    # The host gives `__vis_ext_dir__` to the module of an extension file.
    module = "" if "__vis_ext_dir__" in scope else fn.__module__
    return f"{module}:{qualname}"


def _app_hook_function(
    ref: object, scope: Mapping[str, object]
) -> Callable[..., object]:
    """The function that `ref` from `_app_hook_ref` names in the loaded code.

    `scope` is the namespace of the extension file.
    """
    module, _, qualname = str(ref).partition(":")
    if module:
        import importlib

        scope = vars(importlib.import_module(module))
    try:
        found = _app_hook_part(scope, qualname)
    except (KeyError, AttributeError):
        found = None
    if not callable(found):
        raise LookupError(
            f"the loaded code has no function {qualname!r} for an app hook"
        )
    return found
