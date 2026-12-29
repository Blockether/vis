"""Declare extension callbacks and load one declaration for each module."""

from __future__ import annotations

import ast
import inspect
import json
import os
import re
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass, fields, replace
from dataclasses import field as dataclass_field
from importlib import metadata
from os import PathLike
from threading import RLock
from types import ModuleType
from typing import (
    TYPE_CHECKING,
    Annotated,
    Final,
    Generic,
    Literal,
    NotRequired,
    Protocol,
    TypeAlias,
    TypedDict,
    TypeVar,
    Unpack,
    cast,
    get_args,
    get_origin,
    get_type_hints,
    overload,
)
from weakref import WeakKeyDictionary

from blockether.vis import _binding, _extension_bindings, errors
from blockether.vis._ops import AnyEntity, operation
from blockether.vis._symbols import (
    Automation,
    GlobalApp,
    Grant,
    Keybinding,
    NetworkFilter,
    OpHook,
    SessionApp,
    SlashCommand,
    Symbol,
)
from blockether.vis._wire import AuthorValue, JSONInput, _LazyModule, apply
from blockether.vis.activity import Activity
from blockether.vis.providers import (
    ProviderCredential,
    ProviderLimits,
    ProviderModel,
    ProviderPreset,
    ProviderStatus,
    _Provider,
)

if TYPE_CHECKING:
    from blockether.vis import _extension_contract as _contract
    from blockether.vis import _extension_declaration as _root
    from blockether.vis import _types_generated as _types
    from blockether.vis._symbols import _CatalogSpec, _MethodEntry
else:
    _contract = _LazyModule("blockether.vis._extension_contract")
    _root = _LazyModule("blockether.vis._extension_declaration")
    _types = _LazyModule("blockether.vis._types_generated")

ToolTag = Literal["observation", "mutation", "verification", "external"]


Items: Final[object] = object()
"""Mark the list or tuple that supplies a result's sequence items."""


def _items_field(
    cls: type,
    namespace: Mapping[str, object],
    annotation_name: Callable[[ast.expr, Mapping[str, object]], object],
) -> str | None:
    """Find a dataclass's explicit sequence projection without running annotations."""
    dataclass_fields = {item.name: item.type for item in fields(cls)}
    annotations = dataclass_fields | vars(cls).get("__annotations__", {})
    selected = {}
    for name, annotation in annotations.items():
        if isinstance(annotation, str):
            try:
                node = ast.parse(annotation, mode="eval").body
                if isinstance(node, ast.Constant) and isinstance(node.value, str):
                    node = ast.parse(node.value, mode="eval").body
            except (SyntaxError, ValueError):
                continue
            if (
                isinstance(node, ast.Subscript)
                and isinstance(node.slice, ast.Tuple)
                and annotation_name(node.value, namespace) is Annotated
                and any(
                    annotation_name(item, namespace) is Items
                    for item in node.slice.elts[1:]
                )
            ):
                base = node.slice.elts[0]
                annotation = annotation_name(
                    base.value if isinstance(base, ast.Subscript) else base, namespace
                )
                annotation = Annotated[get_origin(annotation) or annotation, Items]
            else:
                annotation = annotation_name(node, namespace)
        if get_origin(annotation) is Annotated:
            base, *metadata = get_args(annotation)
            if any(value is Items for value in metadata):
                # Only the container matters. An element type can be a forward
                # reference, and other metadata is not needed to find the field.
                origin = get_origin(base) or base
                container: object = origin if origin in (list, tuple) else object
                selected[name] = Annotated[container, Items]
    if not selected:
        return None
    hints = get_type_hints(
        type("_ItemsHints", (), {"__annotations__": selected}), include_extras=True
    )
    if len(hints) > 1:
        raise TypeError(f"{cls.__name__} may mark only one field with Items")
    name, hint = next(iter(hints.items()))
    if name.startswith("_") or name not in dataclass_fields:
        raise TypeError(
            f"{cls.__name__}.{name}: Items requires a public dataclass field"
        )
    if get_args(hint)[0] not in (list, tuple):
        raise TypeError(f"{cls.__name__}.{name}: Items requires a list or tuple")
    return name


def _prompt_audiences() -> tuple[str, ...]:
    """The sessions that can get an extension prompt. The gateway schema owns the names."""
    from blockether.vis import _contracts

    return tuple(
        _contracts.rule(
            "gateway",
            "client_extensions",
            "properties",
            "extensions",
            "items",
            "properties",
            "prompt_audience",
        )["enum"]
    )


def _validate_extension(
    self: _CompiledExtension,
    declarations: Mapping[str, type],
    session_app_type: type,
    global_app_type: type,
) -> None:
    if not isinstance(self.name, str) or not self.name.strip():
        raise ValueError("vis.Extension requires name=<non-empty string>")
    if not isinstance(self.description, str) or not self.description.strip():
        raise ValueError("vis.Extension requires description=<non-empty string>")
    if self.symbols and (not isinstance(self.alias, str) or not self.alias.strip()):
        raise ValueError(
            "vis.Extension requires alias=<string> when symbols are declared"
        )
    for name in ("version", "kind", "alias"):
        if getattr(self, name) is not None and not isinstance(getattr(self, name), str):
            raise TypeError(f"vis.Extension {name} must be a string")
    for name in ("ctx", "activation"):
        if getattr(self, name) is not None and not callable(getattr(self, name)):
            raise ValueError(f"vis.Extension {name} must be a callable")
    if self.prompt is not None and not isinstance(self.prompt, str):
        raise TypeError(
            "vis.Extension prompt must be text; use ctx= for text that changes"
        )
    # The default needs no schema read.
    if self.prompt_audience != "all" and self.prompt_audience not in (
        _prompt_audiences()
    ):
        raise ValueError(
            "vis.Extension prompt_audience must be one of: "
            + ", ".join(_prompt_audiences())
        )
    for name, cls in declarations.items():
        value = getattr(self, name)
        if not isinstance(value, (tuple, list)) or not all(
            isinstance(item, cls) for item in value
        ):
            raise TypeError(
                f"vis.Extension {name} must contain {cls.__name__} declarations"
            )
        object.__setattr__(self, name, tuple(value))
    if self.session_app is not None and not isinstance(
        self.session_app, session_app_type
    ):
        raise TypeError("vis.Extension session_app must be a SessionApp")
    if self.global_app is not None and not isinstance(self.global_app, global_app_type):
        raise TypeError("vis.Extension global_app must be a GlobalApp")
    if not isinstance(self.env, (tuple, list)):
        raise ValueError(
            "vis.Extension permissions env must be a list of environment variable names"
        )
    if self.env:
        from blockether.vis._contracts import schema

        rule = schema("extension")["$defs"]["env_name"]
        if any(
            not isinstance(name, str)
            or len(name) > rule["maxLength"]
            or re.fullmatch(rule["pattern"], name) is None
            for name in self.env
        ):
            raise ValueError(
                "vis.Extension permissions env entries must be environment variable names"
            )
    object.__setattr__(self, "env", tuple(self.env))
    if not isinstance(self.executables, Mapping):
        raise ValueError(
            "vis.Extension permissions executables must map program names to entries"
        )
    if self.executables:
        from blockether.vis._contracts import declaration_problems

        if faults := declaration_problems(
            "extension", "permissions", {"executables": dict(self.executables)}
        ):
            raise ValueError(
                f"vis.Extension permissions executables: {' '.join(faults)}"
            )
    keys = [automation.key for automation in self.automations]
    if repeated := sorted({key for key in keys if keys.count(key) > 1}):
        raise ValueError(f"vis.Extension automations repeat the key {repeated[0]!r}")


def _extension_spec(self: _CompiledExtension) -> _contract.CompiledSpec:
    children = {
        "symbols",
        "slash_commands",
        "keybindings",
        "automations",
        "op_hooks",
        "providers",
        "network_filters",
        "settings",
        "grants",
    }
    spec = {
        field.name: (
            [item._spec() for item in getattr(self, field.name)]
            if field.name in children
            else list(self.env)
            if field.name == "env"
            else self.session_app._spec()
            if field.name == "session_app" and self.session_app is not None
            else self.global_app._spec()
            if field.name == "global_app" and self.global_app is not None
            else getattr(self, field.name)
        )
        for field in fields(self)
    }
    return cast("_contract.CompiledSpec", spec)


def _resolve_env(names: Sequence[str], resolver: Callable[[str], str]) -> None:
    """Resolve declared names before recording a successful load."""
    resolved = json.loads(resolver(json.dumps(list(names)))) or {}
    for name, value in resolved.items():
        os.environ[str(name)] = str(value)


_SettingValue = TypeVar("_SettingValue", bool, str)


def _validate_setting_default(kind: object, default: object, choices: object) -> None:
    """Check setting defaults when there is no engine."""
    if kind == "boolean" and type(default) is not bool:
        raise ValueError("A boolean setting requires a boolean default")
    if kind == "enum" and (
        not isinstance(default, str)
        or not isinstance(choices, (list, tuple))
        or default not in choices
    ):
        raise ValueError("A choice setting requires a default from its string choices")
    if kind == "string" and not isinstance(default, str):
        raise ValueError("A text setting requires a string default")


@dataclass(frozen=True, slots=True, kw_only=True)
class _SettingDeclaration(Generic[_SettingValue]):
    """The data of one setting declaration."""

    id: str
    label: str
    default: _SettingValue
    type: str = "boolean"
    choices: Sequence[str] = ()
    scopes: Sequence[str] | None = None
    description: str | None = None
    parent: str | None = None
    on_change: Callable[[AuthorValue, AuthorValue, str], object] | None = None
    is_secret: bool = False
    read: Callable[[str], _SettingValue | None] | None = None
    write: Callable[[str, _SettingValue | None], object] | None = None

    def _prepare(self) -> None:
        for name, value in (("scopes", self.scopes), ("choices", self.choices)):
            if name == "scopes" and value is None:
                continue
            if not isinstance(value, (list, tuple)):
                raise TypeError(f"Setting {name} must be a list or tuple")
            object.__setattr__(self, name, tuple(value))
        if self.on_change is not None and not callable(self.on_change):
            raise TypeError("Setting on_change must be callable")
        if any(
            callback is not None and not callable(callback)
            for callback in (self.read, self.write)
        ):
            raise TypeError("Setting read and write must be callable")
        if inspect.iscoroutinefunction(self.read):
            raise TypeError("Setting read must not be async: value() calls it")

    def _spec(self) -> dict[str, object]:
        spec = {
            "id": self.id,
            "label": self.label,
            "default": self.default,
            "type": self.type,
        }
        if self.scopes is not None:
            spec["scopes"] = list(self.scopes)
        if self.choices:
            spec["choices"] = list(self.choices)
        if self.description is not None:
            spec["description"] = self.description
        if self.parent is not None:
            spec["parent"] = self.parent
        if self.on_change is not None:
            spec["on_change"] = self.on_change
        if self.read is not None:
            spec["read"] = self.read
        if self.write is not None:
            spec["write"] = self.write
        if self.is_secret:
            spec["is_secret"] = True
        return spec


class Setting(AnyEntity, Generic[_SettingValue]):
    """A declared setting. Read it with the binding of the current callback."""

    def __init__(
        self,
        extension: str,
        name: str,
        default: _SettingValue,
        *,
        scope: str | None = None,
        _read: Callable[[str], _SettingValue | None] | None = None,
    ) -> None:
        self._data = {
            "id": name,
            "extension": extension,
            "name": name,
            "scope": scope,
            "default": default,
            "read": _read,
        }

    @operation("Setting.get", kind="method")
    def get(self) -> _SettingValue:
        """Read the current effective value of the setting."""
        ...


_F = TypeVar("_F", bound=Callable[..., object])
_Decorated = TypeVar("_Decorated", bound=Callable[..., object])
_M = TypeVar(
    "_M",
    bound="Callable[..., object] | staticmethod[..., object] | classmethod[AuthorValue, ..., object]",
)


_ProviderCallback = Literal[
    "get_token_fn",
    "detect_fn",
    "status_fn",
    "logout_fn",
    "limits_fn",
    "refresh_token_fn",
    "auth_fn",
    "auth_prompt_fn",
    "enrich_models_fn",
    "on_selected_fn",
]
_PROVIDER_CALLBACKS = get_args(_ProviderCallback)


class _ProviderOptions(TypedDict, total=False):
    preset: ProviderPreset | None
    is_managed: bool
    get_token_fn: Callable[[], ProviderCredential | None] | None
    detect_fn: Callable[[], ProviderCredential | None] | None
    status_fn: Callable[[], ProviderStatus | None] | None
    logout_fn: Callable[[], None] | None
    limits_fn: Callable[[], ProviderLimits | None] | None
    refresh_token_fn: (
        Callable[[str | None], ProviderCredential | None]
        | Callable[[], ProviderCredential | None]
        | None
    )
    auth_fn: Callable[[Callable[[str], None]], str | bool | None] | None
    auth_prompt_fn: Callable[[], Sequence[str] | str | None] | None
    enrich_models_fn: (
        Callable[
            [Mapping[str, JSONInput], Mapping[str, JSONInput]],
            Sequence[ProviderModel] | None,
        ]
        | None
    )
    on_selected_fn: Callable[[Mapping[str, JSONInput]], None] | None


def _method_function(value: object) -> AuthorValue:
    """Return the function under a method descriptor, or the value itself."""
    return value.__func__ if isinstance(value, (staticmethod, classmethod)) else value


_DecoratedMethod = TypeVar(
    "_DecoratedMethod",
    bound="Callable[..., object] | staticmethod[..., object] | classmethod[AuthorValue, ..., object]",
)


class _Decorator(Protocol):
    def __call__(self, fn: _F, /) -> _F: ...


class _MethodDecorator(Protocol):
    def __call__(self, fn: _M, /) -> _M: ...


@dataclass(frozen=True, slots=True, kw_only=True)
class _CompiledExtension:
    """Validate the extension records and expose them to the callback bridge."""

    name: str
    description: str
    version: str | None = None
    kind: str | None = None
    alias: str | None = None
    activation: Callable[..., object] | None = None
    symbols: Sequence[Symbol] = ()
    prompt: str | None = None
    prompt_audience: str = "all"
    slash_commands: Sequence[SlashCommand] = ()
    keybindings: Sequence[Keybinding] = ()
    session_app: SessionApp | None = None
    global_app: GlobalApp | None = None
    automations: Sequence[Automation] = ()
    op_hooks: Sequence[OpHook] = ()
    ctx: Callable[..., object] | None = None
    providers: Sequence[_Provider] = ()
    network_filters: Sequence[NetworkFilter] = ()
    settings: Sequence[_SettingDeclaration[bool] | _SettingDeclaration[str]] = ()
    env: Sequence[str] = ()
    grants: Sequence[Grant] = ()
    executables: Mapping[str, _types.ExtensionExecutable] = dataclass_field(
        default_factory=dict
    )

    def __post_init__(self) -> None:
        _validate_extension(
            self,
            {
                "symbols": Symbol,
                "slash_commands": SlashCommand,
                "keybindings": Keybinding,
                "automations": Automation,
                "op_hooks": OpHook,
                "providers": _Provider,
                "network_filters": NetworkFilter,
                "settings": _SettingDeclaration,
                "grants": Grant,
            },
            SessionApp,
            GlobalApp,
        )

    def _spec(self) -> _contract.CompiledSpec:
        return _extension_spec(self)


class _BindReply(TypedDict):
    """What a package tells after its entry module ran."""

    bound: list[str]
    grants: NotRequired[list[_types.ExtensionGrant]]


_ValidateSettings: TypeAlias = Callable[
    [list[dict[str, object]]], Sequence[Mapping[str, object]]
]
"""Checks the settings of an extension and fills their scopes."""


class Extension:
    """Declare one extension and the callbacks that it exports."""

    def __init__(
        self,
        name: str | None = None,
        *,
        description: str | None = None,
        declaration: Mapping[str, object] | None = None,
        alias: str | None = None,
        version: str | None = None,
        prompt: str | None = None,
        permissions: Mapping[str, object] | None = None,
        activation: Callable[..., object] | None = None,
        kind: str | None = None,
        prompt_audience: str = "all",
        ctx: Callable[..., object] | None = None,
        symbols: Sequence[Symbol] = (),
        slash_commands: Sequence[SlashCommand] = (),
        keybindings: Sequence[Keybinding] = (),
        session_app: SessionApp | None = None,
        global_app: GlobalApp | None = None,
        automations: Sequence[Automation] = (),
        op_hooks: Sequence[OpHook] = (),
        providers: Sequence[_Provider] = (),
        network_filters: Sequence[NetworkFilter] = (),
        settings: Sequence[_SettingDeclaration[bool] | _SettingDeclaration[str]] = (),
    ) -> None:
        if prompt is not None and not isinstance(prompt, str):
            raise TypeError(
                "vis.Extension prompt must be text; use ctx= for text that changes"
            )
        package = _extension_bindings.current.get()
        if declaration is not None:
            if package is not None:
                raise TypeError("Vis already supplies the package declaration")
            from ._contracts import declaration_problems

            data = _extension_bindings.to_wire(declaration)
            if faults := declaration_problems("extension", None, data):
                raise ValueError(f"Invalid package declaration: {' '.join(faults)}")
            package = _extension_bindings.PackageBindings(
                cast("_root.ExtensionDeclaration", data)
            )
        self._package = package
        if package is not None:
            if any(
                (
                    name is not None,
                    description is not None,
                    alias is not None,
                    version is not None,
                    permissions is not None,
                    kind is not None,
                    prompt is not None,
                    prompt_audience != "all",
                    symbols,
                    slash_commands,
                    keybindings,
                    session_app,
                    global_app,
                    automations,
                    op_hooks,
                    providers,
                    network_filters,
                    settings,
                )
            ):
                raise TypeError("Declare package metadata only in vis-extension.json")
            name = package.declaration["name"]
            description = package.declaration["description"]
            alias = package.declaration.get("alias")
            version = package.declaration.get("version")
            kind = package.declaration.get("category")
            permissions = package.declaration.get("permissions", {})
            for callback_kind, fn in (
                ("activation", activation),
                ("context", ctx),
            ):
                if fn is not None:
                    if not callable(fn):
                        raise TypeError(
                            f"Python {callback_kind} binding must be callable"
                        )
                    package.bind(callback_kind, fn)
        if name is None or description is None:
            argument = "name" if name is None else "description"
            raise TypeError(f"Extension is missing the required argument {argument!r}")
        self.name = name
        self.description = description
        self.alias: str | None = (
            name.removeprefix("vis-").replace("-", "_")
            if alias is None and isinstance(name, str)
            else alias
        )
        self.version = version
        self.prompt = prompt
        if permissions is None:
            permissions = {}
        if not isinstance(permissions, Mapping) or not set(permissions) <= {
            "files",
            "env",
            "executables",
        }:
            raise ValueError(
                "vis.Extension permissions may name only files, env and executables"
            )
        files = permissions.get("files", ())
        if not isinstance(files, (tuple, list)) or not all(
            isinstance(row, Mapping) for row in files
        ):
            raise ValueError("vis.Extension permissions files must be a list of rows")
        self.env: tuple[str, ...] = _copy_declarations(permissions.get("env", ()))
        self.executables = cast(
            "dict[str, _types.ExtensionExecutable]",
            _extension_bindings.to_wire(permissions.get("executables", {})),
        )
        self.activation = activation
        self.kind = kind
        self.prompt_audience = prompt_audience
        self.ctx = ctx
        self._initial = {
            "symbols": _copy_declarations(symbols),
            "slash_commands": _copy_declarations(slash_commands),
            "keybindings": _copy_declarations(keybindings),
            "automations": _copy_declarations(automations),
            "op_hooks": _copy_declarations(op_hooks),
            "providers": _copy_declarations(providers),
            "network_filters": _copy_declarations(network_filters),
            "settings": _copy_declarations(settings),
            "grants": tuple(
                Grant(
                    row.get("path", ""),
                    row.get("mode", "read"),
                    reason=row.get("reason", ""),
                )
                for row in files
            )
            if package is None
            else (),
        }
        self._apps = {"session_app": session_app, "global_app": global_app}
        self._pending: dict[str, list[Callable[[], object]]] = {}
        self._compiled: tuple[object, dict[str, object], _CompiledExtension] | None = (
            None
        )
        self._methods: dict[int, _MethodEntry] = {}

    def _add(self, field: str, factory: Callable[[], object]) -> None:
        self._pending.setdefault(field, []).append(factory)
        self._compiled = None

    @overload
    def tool(
        self,
        fn: _F,
        /,
        *,
        tag: ToolTag = "observation",
        name: str | None = None,
        is_hidden: bool = False,
        activity: Activity | None = None,
        detachable: bool = True,
    ) -> _F: ...

    @overload
    def tool(
        self,
        fn: None = None,
        /,
        *,
        tag: ToolTag = "observation",
        name: str | None = None,
        is_hidden: bool = False,
        activity: Activity | None = None,
        detachable: bool = True,
    ) -> _Decorator: ...

    def tool(
        self,
        fn: _F | None = None,
        /,
        *,
        tag: ToolTag = "observation",
        name: str | None = None,
        is_hidden: bool = False,
        activity: Activity | None = None,
        detachable: bool = True,
    ) -> _F | _Decorator:
        """Export a function as a tool."""

        def decorate(actual: _Decorated) -> _Decorated:
            if self._package is not None:
                self._package.bind("tool", actual, name=name, activity=activity)
                return actual
            self._add(
                "symbols",
                lambda: Symbol(
                    actual,
                    name,
                    tag,
                    is_hidden,
                    activity,
                    detachable,
                ),
            )
            return actual

        return decorate if fn is None else decorate(fn)

    def expose(self, obj: object, *, name: str | None = None) -> None:
        """Export the public methods of an object under one name."""
        public_name = name if name is not None else type(obj).__name__
        if self._package is not None:
            self._package.expose(public_name, obj)
            return
        self._add(
            "symbols",
            lambda: Symbol(
                obj,
                name=public_name,
                _method_metadata={
                    key: (fn, tag, hidden, activity)
                    for key, (fn, tag, hidden, activity) in self._methods.items()
                },
            ),
        )

    @overload
    def method(
        self,
        fn: _M,
        /,
        *,
        tag: ToolTag = "observation",
        is_hidden: bool = False,
        activity: Activity | None = None,
    ) -> _M: ...

    @overload
    def method(
        self,
        fn: None = None,
        /,
        *,
        tag: ToolTag = "observation",
        is_hidden: bool = False,
        activity: Activity | None = None,
    ) -> _MethodDecorator: ...

    def method(
        self,
        fn: _M | None = None,
        /,
        *,
        tag: ToolTag = "observation",
        is_hidden: bool = False,
        activity: Activity | None = None,
    ) -> _M | _MethodDecorator:
        """Set tool metadata for a method on an exposed object."""

        def decorate(actual: _DecoratedMethod) -> _DecoratedMethod:
            # Preserve the descriptor type in the result of this decorator.
            declared = _method_function(actual)
            if self._package is not None and id(declared) in self._methods:
                raise ValueError(
                    f"Duplicate Python binding for method {declared.__qualname__!r}"
                )
            self._methods[id(declared)] = (declared, tag, is_hidden, activity)
            self._compiled = None
            return actual

        return decorate if fn is None else decorate(fn)

    def slash(
        self,
        name: str | None = None,
        *,
        description: str | None = None,
        usage: str | None = None,
        saveable: bool = False,
    ) -> _Decorator:
        """Register a user-facing slash command."""

        def decorate(fn: _F) -> _F:
            if self._package is not None:
                self._package.bind("slash", fn, name=name)
                return fn

            def build() -> SlashCommand:
                if name is None:
                    raise TypeError(
                        "slash requires a name without a package declaration"
                    )
                return SlashCommand(name, fn, description, usage, saveable)

            self._add("slash_commands", build)
            return fn

        return decorate

    def keybinding(
        self,
        key: str,
        *,
        command: str | None = None,
        action: str | None = None,
        label: str | None = None,
        group: str | None = None,
    ) -> _Decorator | None:
        """Bind a callback, a slash command or a TUI action to a key."""

        def add(fn: Callable[..., object] | None) -> None:
            if self._package is not None:
                if fn is None:
                    raise TypeError(f"Declare keybinding {key!r} in vis-extension.json")
                self._package.bind("keybinding", fn, name=key)
                return
            self._add(
                "keybindings",
                lambda: Keybinding(key, command, action, label, group, fn),
            )

        if command is not None or action is not None:
            add(None)
            return None

        def decorate(fn: _F) -> _F:
            add(fn)
            return fn

        return decorate

    def automation(
        self,
        key: str | None = None,
        *,
        triggers: Sequence[Mapping[str, object]] = (),
        name: str | None = None,
        description: str | None = None,
        session: str = "temporary",
        push: bool = True,
        enabled: bool = True,
    ) -> _Decorator:
        """Run a callback when an automation trigger fires."""
        rules = _copy_declarations(triggers)

        def decorate(fn: _F) -> _F:
            if self._package is not None:
                self._package.bind("automation", fn, name=key)
                return fn

            def build() -> Automation:
                if key is None:
                    raise TypeError(
                        "automation requires a key without a package declaration"
                    )
                return Automation(
                    key=key,
                    run=fn,
                    triggers=rules,
                    name=name,
                    doc=description,
                    session=session,
                    push=push,
                    enabled=enabled,
                )

            self._add("automations", build)
            return fn

        return decorate

    def hook(
        self,
        id: str | None = None,
        *,
        when: Literal["before", "after"] | None = None,
        op: str | Sequence[str] = (),
        is_async: bool = False,
    ) -> _Decorator:
        """Run a callback before or after a host operation."""
        operations = (op,) if isinstance(op, str) else _copy_declarations(op)

        def decorate(fn: _F) -> _F:
            if self._package is not None:
                self._package.bind("hook", fn, name=id)
                return fn

            def build() -> OpHook:
                if when is None:
                    raise TypeError(
                        "hook requires a phase without a package declaration"
                    )
                return OpHook(operations, fn, when, is_async)

            self._add("op_hooks", build)
            return fn

        return decorate

    def provider(
        self,
        id: str | None = None,
        label: str | None = None,
        *,
        callback: _ProviderCallback = "get_token_fn",
        **options: Unpack[_ProviderOptions],
    ) -> _Decorator:
        """Register a provider with the decorated function in the given callback slot."""

        def decorate(fn: _F) -> _F:
            if self._package is not None:
                self._package.bind("provider", fn, name=id, slot=callback)
                for slot in _PROVIDER_CALLBACKS:
                    if (extra := options.get(slot)) is not None:
                        self._package.bind("provider", extra, name=id, slot=slot)
                return fn

            def build() -> _Provider:
                if id is None or label is None:
                    raise TypeError(
                        "provider requires id and label without a package declaration"
                    )
                if callback not in _PROVIDER_CALLBACKS:
                    raise ValueError(f"Unknown provider callback {callback!r}")
                if callback in options:
                    raise TypeError(
                        f"Provider callback {callback!r} is already declared"
                    )
                return _Provider(id, label, **{**options, callback: fn})

            self._add("providers", build)
            return fn

        return decorate

    @overload
    def network_filter(self, fn: _F, /, *, id: str | None = None) -> _F: ...

    @overload
    def network_filter(
        self, fn: None = None, /, *, id: str | None = None
    ) -> _Decorator: ...

    def network_filter(
        self, fn: _F | None = None, /, *, id: str | None = None
    ) -> _F | _Decorator:
        """Register a callback for network policy."""

        def decorate(actual: _Decorated) -> _Decorated:
            if self._package is not None:
                self._package.bind("network_filter", actual, name=id)
                return actual
            self._add("network_filters", lambda: NetworkFilter(actual))
            return actual

        return decorate if fn is None else decorate(fn)

    def setting(
        self,
        name: str,
        *,
        label: str | None = None,
        default: _SettingValue | None = None,
        type: str = "boolean",
        choices: Sequence[str] = (),
        scopes: Sequence[str] | None = None,
        description: str | None = None,
        parent: str | None = None,
        on_change: Callable[[AuthorValue, AuthorValue, str], object] | None = None,
        is_secret: bool = False,
        read: Callable[[str], _SettingValue | None] | None = None,
        write: Callable[[str, _SettingValue | None], object] | None = None,
    ) -> Setting[_SettingValue]:
        """Declare a setting and return the handle that reads it."""
        if self._package is not None:
            rows = {
                row["id"]: row for row in self._package.declaration.get("settings", ())
            }
            if name not in rows:
                raise ValueError(f"Unknown Python setting {name!r}")
            for slot, fn in (
                ("on_change", on_change),
                ("read", read),
                ("write", write),
            ):
                if fn is not None:
                    self._package.bind("setting", fn, name=name, slot=slot)
            return Setting(self.name, name, rows[name]["default"], _read=read)
        if label is None or default is None:
            raise TypeError(
                "setting requires label and default without a package declaration"
            )
        declaration = _SettingDeclaration(
            id=name,
            label=label,
            default=default,
            type=type,
            choices=_copy_declarations(choices),
            scopes=_copy_declarations(scopes),
            description=description,
            parent=parent,
            on_change=on_change,
            is_secret=is_secret,
            read=read,
            write=write,
        )
        self._add("settings", lambda: declaration)
        return Setting(self.name, name, default, _read=read)

    def grant(
        self,
        path: str | PathLike[str],
        mode: Literal["read", "read_write"] = "read",
        *,
        reason: str,
    ) -> None:
        """Add a path to `permissions.files`. A package asks for it at bind time."""
        if self._package is not None:
            grant = Grant(path, mode, reason=reason)
            self._package.add_grant(
                {
                    "path": cast(str, grant.path),
                    "mode": grant.mode,
                    "reason": grant.reason,
                }
            )
        else:
            self._add("grants", lambda: Grant(path, mode, reason=reason))

    def app(
        self,
        *,
        placement: Literal["session", "global"] | None = None,
        key: str | None = None,
        title: str | None = None,
        icon: str | None = None,
        surfaces: Mapping[str, object] | None = None,
        roles: Sequence[str] | None = None,
    ) -> _Decorator:
        """Declare the function that opens a session or global app."""

        def decorate(fn: _F) -> _F:
            if self._package is not None:
                self._package.bind("app", fn, name=key)
                return fn

            def build() -> SessionApp | GlobalApp:
                if title is None or key is None:
                    raise TypeError(
                        "app requires key and title without a package declaration"
                    )
                if placement == "session":
                    return SessionApp(key, title, fn, icon, surfaces, roles)
                if placement != "global":
                    raise ValueError("App placement must be 'session' or 'global'")
                if surfaces is not None or roles is not None:
                    raise TypeError("Global apps do not accept surfaces or roles")
                return GlobalApp(key, title, fn, icon)

            self._add(f"{placement}_app", build)
            return fn

        return decorate

    def app_action(self, id: str | None = None) -> _Decorator:
        """Bind a named app hook from the package declaration."""
        return self._package_callback("app_action", id)

    def callback(self, kind: Literal["activation", "context"]) -> _Decorator:
        """Bind a package activation or context callback."""
        return self._package_callback(kind, kind)

    def _package_callback(self, kind: str, id: str | None) -> _Decorator:
        if self._package is None:
            raise TypeError(f"{kind} requires a version 2 package declaration")
        package = self._package

        def decorate(fn: _F) -> _F:
            package.bind(kind, fn, name=id)
            return fn

        return decorate

    def _tool_specs(self) -> tuple[_CatalogSpec, ...]:
        """Compile only tool declarations for the offline catalog."""
        if self._package is not None:
            return self._package.tool_specs()
        symbols: list[Symbol] = [
            *self._initial["symbols"],
            *(cast(Symbol, make()) for make in self._pending.get("symbols", ())),
        ]
        return tuple(symbol._spec() for symbol in symbols)

    def _compile(
        self,
        *,
        setting_declarations: _ValidateSettings | None = None,
    ) -> _CompiledExtension:
        binding = _binding.current.get()
        host = binding.backend if binding is not None else None
        validate = setting_declarations or getattr(host, "setting_declarations", None)
        context = setting_declarations or (host if validate is not None else None)
        header: dict[str, object] = {
            "name": self.name,
            "description": self.description,
            "alias": self.alias,
            "version": self.version,
            "prompt": self.prompt,
            "env": _copy_declarations(self.env),
            "executables": _extension_bindings.to_wire(self.executables),
            "activation": self.activation,
            "kind": self.kind,
            "prompt_audience": self.prompt_audience,
            "ctx": self.ctx,
        }
        if self._compiled is not None:
            owner, previous, compiled = self._compiled
            if owner is context and header == previous:
                return compiled

        members = dict(self._initial)
        apps = dict(self._apps)
        for field, factories in self._pending.items():
            values = tuple(factory() for factory in factories)
            if field in members and isinstance(members[field], tuple):
                members[field] = (*members[field], *values)
            elif field not in members:
                if len(values) != 1 or apps.get(field) is not None:
                    raise ValueError(f"An extension can declare only one {field}")
                apps[field] = values[0]
        if isinstance(members["settings"], tuple):
            members["settings"] = _validate_settings(members["settings"], validate)
        compiled = apply(_CompiledExtension, {**header, **members, **apps})
        self._compiled = (context, header, compiled)
        return compiled

    def _declaration(
        self,
    ) -> tuple[_root.ExtensionDeclaration, _contract.Callbacks]:
        from ._extension_contract import project

        if self._package is not None:
            self._package.finish(self._methods)
            declaration = _extension_bindings.to_wire(self._package.declaration)
            return (
                cast("_root.ExtensionDeclaration", declaration),
                self._package.callbacks,
            )
        return project(self._compile()._spec())

    def _bind_reply(self) -> _BindReply:
        reply: _BindReply = {"bound": []}
        if self._package is not None:
            reply["bound"] = sorted(
                self._package.targets[cid] for cid in self._package.callbacks
            )
            if self._package.grants:
                reply["grants"] = [grant.copy() for grant in self._package.grants]
        return reply

    def to_declaration(self) -> _root.ExtensionDeclaration:
        """Return the JSON declaration. Callback IDs refer to local implementations."""
        return self._declaration()[0]


def _copy_declarations(values: object) -> AuthorValue:
    """Copy lists and tuples. Preserve other values for validation."""
    return tuple(values) if isinstance(values, (list, tuple)) else values


def _validate_settings(
    settings: tuple[AuthorValue, ...],
    host_validate: _ValidateSettings | None,
) -> tuple[AuthorValue, ...]:
    if not settings or not all(
        isinstance(item, _SettingDeclaration) for item in settings
    ):
        return settings  # The extension reports the invalid declaration type.

    specs = []
    declarations = []
    for setting in settings:
        declaration = replace(setting)
        declaration._prepare()
        spec = declaration._spec()
        spec.pop("on_change", None)
        # The host needs only the presence of the storage callbacks.
        for callback in ("read", "write"):
            if callback in spec:
                spec[callback] = True
        specs.append(spec)
        declarations.append(declaration)
    if host_validate is None:
        validated = [_local_setting_declaration(spec) for spec in specs]
    else:
        validated = host_validate(specs)
    return tuple(
        replace(declaration, scopes=tuple(cast("Sequence[str]", spec["scopes"])))
        for declaration, spec in zip(declarations, validated, strict=True)
    )


def _local_setting_declaration(spec: Mapping[str, object]) -> dict[str, object]:
    from blockether.vis import _contracts

    spec = dict(spec)
    storage = {key: spec.pop(key) for key in ("read", "write") if key in spec}
    for rule, value in (
        ("setting_storage_callbacks", storage),
        ("sdk_setting_choices", spec),
    ):
        if problems := _contracts.problems("toggle", rule, value):
            raise ValueError(f"Invalid setting {spec.get('id')}: {' '.join(problems)}")
    spec.setdefault(
        "scopes",
        _contracts.rule("toggle", "contribution", "properties", "scopes")["default"],
    )
    if problems := _contracts.problems("toggle", "contribution", spec):
        name = spec.get("id")
        label = (
            f"Invalid setting {name}" if isinstance(name, str) else "Invalid setting"
        )
        raise ValueError(f"{label}: {' '.join(problems)}")
    _validate_setting_default(spec["type"], spec["default"], spec.get("choices", ()))
    return spec


_Loaded = WeakKeyDictionary[ModuleType, Extension]
_loaded: _Loaded = WeakKeyDictionary()
_load_lock = RLock()


def _process_env(names_json: str) -> str:
    names = json.loads(names_json)
    return json.dumps({name: os.environ[name] for name in names if name in os.environ})


def _load(
    module: ModuleType, extension: Extension, resolve_env: Callable[[str], str]
) -> Extension:
    with _load_lock:
        if previous := _loaded.get(module):
            if previous is not extension:
                raise errors.AmbiguousExtension(
                    f"{module.__name__} already loaded another Extension"
                )
            return previous
        if extension._package is None:
            extension._compile()
            _resolve_env(extension.env, resolve_env)
        _loaded[module] = extension
        return extension


def _module_extension(module: ModuleType) -> Extension:
    """Find the one module-level extension without loading its environment."""
    matches = {
        id(value): value
        for value in vars(module).values()
        if isinstance(value, Extension)
    }
    if not matches:
        raise errors.ExtensionNotFound(f"No Extension in {module.__name__}")
    if len(matches) > 1:
        raise errors.AmbiguousExtension(f"More than one Extension in {module.__name__}")
    return next(iter(matches.values()))


def discover(
    module: ModuleType,
    *,
    resolve_env: Callable[[str], str] = _process_env,
) -> Extension:
    """Load the one module-level extension, or report an invalid module."""
    return _load(module, _module_extension(module), resolve_env)


def load_entry_point(
    name: str, *, resolve_env: Callable[[str], str] = _process_env
) -> Extension:
    """Load a `vis.extensions` entry point by its installed name."""
    from importlib import import_module

    entries = list(metadata.entry_points(group="vis.extensions", name=name))
    if not entries:
        raise errors.ExtensionNotFound(f"No vis.extensions entry point named {name!r}")
    if len(entries) > 1:
        raise errors.AmbiguousExtension(
            f"More than one vis.extensions entry point named {name!r}"
        )
    entry = entries[0]
    value = entry.load()
    if isinstance(value, ModuleType):
        return discover(value, resolve_env=resolve_env)
    if not isinstance(value, Extension):
        raise errors.ExtensionNotFound(
            f"Entry point {name!r} does not name an Extension"
        )
    return _load(import_module(entry.module), value, resolve_env)
