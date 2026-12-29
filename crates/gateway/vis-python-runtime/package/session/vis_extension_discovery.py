"""Discover and bind a loose SDK extension inside its package worker."""

from __future__ import annotations

import inspect
import sys
from pathlib import Path

from vis_extension_dependencies import Fault

TYPE_CHECKING = False
if TYPE_CHECKING:
    from collections.abc import Callable, Mapping, Sequence
    from types import ModuleType
    from typing import Protocol

    from blockether.vis import _types_generated as _types
    from blockether.vis._extension_contract import Callbacks, SettingSpec
    from blockether.vis._wire import AuthorValue, JSONObject
    from vis_extension_peer import Extension, Handler

    class LoadModule(Protocol):
        """Run the file of an extension as a module."""

        def __call__(
            self, path: Path, display_path: Path | None = None, *, name: str = ...
        ) -> ModuleType: ...


def loose_entry(
    root: str, entry: object, entry_file: Callable[[str, str], Path]
) -> Path:
    if (
        not isinstance(entry, str)
        or not 1 <= len(entry) <= 255
        or any(char in "/\\:#" or ord(char) < 32 or ord(char) == 127 for char in entry)
    ):
        raise Fault("invalid-entry", "Give the base name of the loose extension.")
    return entry_file(root, entry)


def discover_loose(
    path: Path,
    load_module: LoadModule,
    source_dir: str | None = None,
    name: str = "__vis_extension__",
) -> LooseExtension:
    origin = path.parent if source_dir is None else Path(source_dir)
    if not origin.is_absolute() or not origin.is_dir():
        raise Fault(
            "invalid-entry",
            "Give the absolute source directory of the loose extension.",
        )
    sdk = Path(__file__).resolve().with_name("sdk")
    sys.path[0:0] = [str(sdk), str(origin)]
    from blockether.vis._contracts import host_checks
    from blockether.vis._declare import _module_extension
    from blockether.vis._extension_contract import project
    from blockether.vis._logging import install as install_logging

    install_logging()
    # Each lane of a shared worker gives its own module name.
    token = host_checks.set(True)
    try:
        module = load_module(path, origin / path.name, name=name)
        compiled = _module_extension(module)._compile(setting_declarations=setting_rows)
    finally:
        host_checks.reset(token)
    declaration, handlers = project(compiled._spec())
    declaration["implementations"] = {"python": path.name}
    # The active-runtime form of the declaration retains legacy names and does
    # not require publication metadata. Grants remain requests, not authority.
    apps = {
        f"apps/{app.key}": app.open
        for app in (compiled.session_app, compiled.global_app)
        if app is not None
    }
    return LooseExtension(path, source_dir, declaration, handlers, apps)


def setting_rows(rows: Sequence[SettingSpec]) -> list[SettingSpec]:
    # The host validates the full declaration before bind. Add the defaults that
    # legacy registrations need without importing an external validator in the jail.
    from blockether.vis._contracts import setting_scopes
    from blockether.vis._declare import _validate_setting_default

    scopes = setting_scopes()
    normalized: list[SettingSpec] = []
    for row in rows:
        _validate_setting_default(row["type"], row["default"], row.get("choices", ()))
        full = row.copy()
        full.setdefault("scopes", scopes)
        normalized.append(full)
    return normalized


class LooseExtension:
    def __init__(
        self,
        path: Path,
        source_dir: str | None,
        declaration: _types.Extension,
        handlers: Callbacks,
        apps: Mapping[str, Handler],
    ) -> None:
        self.path = path
        self.source_dir = source_dir
        self.declaration = declaration
        self.tools = {
            key.removeprefix("tool:"): fn
            for key, fn in handlers.items()
            if key.startswith("tool:")
        }
        self.callbacks = callback_targets(declaration, handlers, apps)

    def bind(self, worker: Extension) -> _types.RuntimeProtocolBindResult:
        from blockether.vis._backend._extension_services import ServiceBackend

        worker.owner = self.declaration["name"]
        worker.backend = ServiceBackend()
        worker.backend.bind_view_actions(self.callbacks)
        worker.discovered = self
        worker.tools = self.tools
        worker.callbacks = self.callbacks
        return {"bound": sorted({*self.tools, *self.callbacks})}

    def call(self, target: str, arguments: JSONObject) -> AuthorValue:
        from blockether.vis._symbols import _call_arguments, _inert_signature

        handler = self.tools[target]
        parameters = tuple(
            _inert_signature(
                inspect.unwrap(handler, stop=lambda fn: inspect.ismethod(fn))
            ).parameters.values()
        )
        args, kwargs = loose_arguments(target, parameters, arguments)
        args, kwargs = _call_arguments(handler, args, kwargs)
        return handler(*args, **kwargs)


def callback_targets(
    declaration: _types.Extension,
    handlers: Callbacks,
    apps: Mapping[str, Handler],
) -> dict[str, Handler]:
    """Use canonical RPC paths, not the SDK's private registration handles."""
    targets = dict(apps)
    for kind in ("prompt", "activation", "context"):
        row = declaration.get(kind)
        if isinstance(row, dict):
            targets[kind] = handlers[row["handler"]]
    for kind, field in (
        ("hooks", "id"),
        ("slash_commands", "name"),
        ("keybindings", "key"),
        ("automations", "key"),
        ("network_filters", None),
    ):
        for index, row in enumerate(declaration.get(kind, ())):
            if "handler" in row:
                name = index if field is None else row[field]
                targets[f"{kind}/{name}"] = handlers[row["handler"]]
    for row in declaration.get("settings", ()):
        for slot in ("read", "write", "on_change"):
            if (handle := row.get(slot)) is not None:
                targets[f"settings/{row['id']}/{slot}"] = handlers[handle]
    for row in declaration.get("providers", ()):
        for slot, handle in row.get("callbacks", {}).items():
            targets[f"providers/{row['id']}/{slot}"] = handlers[str(handle)]
    return targets


def loose_arguments(
    target: str,
    parameters: Sequence[inspect.Parameter],
    arguments: dict[str, AuthorValue],
) -> tuple[list[AuthorValue], dict[str, AuthorValue]]:
    """Use the registered signature, including positional-only and keyword-only keys."""
    if not isinstance(arguments, dict):
        raise TypeError(f"Tool {target!r}: give an object of arguments")
    if unknown := arguments.keys() - {p.name for p in parameters}:
        raise TypeError(f"Tool {target!r}: unknown parameter {min(unknown)!r}")
    varargs = next(
        (arguments.get(p.name, ()) for p in parameters if p.kind is p.VAR_POSITIONAL),
        (),
    )
    args: list[AuthorValue] = []
    kwargs: dict[str, AuthorValue] = {}
    for p in parameters:
        if p.kind is p.VAR_POSITIONAL:
            args.extend(varargs)
        elif p.kind is p.VAR_KEYWORD:
            extra = arguments.get(p.name, {})
            if kwargs.keys() & extra.keys():
                raise TypeError(f"Tool {target!r}: duplicate keyword argument")
            kwargs.update(extra)
        elif p.kind is p.POSITIONAL_ONLY or (
            varargs and p.kind is p.POSITIONAL_OR_KEYWORD
        ):
            if p.name not in arguments and p.default is p.empty:
                raise TypeError(
                    f"Tool {target!r}: missing required parameter {p.name!r}"
                )
            args.append(arguments.get(p.name, p.default))
        elif p.name in arguments:
            kwargs[p.name] = arguments[p.name]
    return args, kwargs
