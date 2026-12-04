"""Bind the shared SDK to one extension namespace and seal its callbacks."""

# ── The host's handle on this extension's Python callables ───────────────────
#
# A callable cannot cross to Clojure: what crosses is JSON text. So every
# callable the registration carries is SEALED here — kept in this module under
# an id, and replaced in the payload by `{"__vis_callable__": id}` — and the
# host invokes it later by that id. The seal is recursive because a spec nests
# callables inside dicts and lists (a provider's `auth_fn`, a symbol's `fn`).

import asyncio as _vis_asyncio
import inspect as _vis_inspect
import json as _vis_json
import types as _vis_types
from dataclasses import replace as _vis_replace

import vis_sdk as _vis_sdk

_vis_sdk.load()
_vis_sdk.inherit_thread_binding()

from blockether.vis import _binding as _vis_binding  # noqa: E402
from blockether.vis import _declare as _vis_declare  # noqa: E402
from blockether.vis import _extension_bindings as _vis_bindings  # noqa: E402
from blockether.vis import _logging as _vis_logging  # noqa: E402
from blockether.vis import _records as _vis_records  # noqa: E402
from blockether.vis import _symbols as _vis_symbols  # noqa: E402
from blockether.vis import errors as _vis_errors  # noqa: E402
from blockether.vis._backend.host import HostBackend as _VisHostBackend  # noqa: E402

_vis_callables = {}
_vis_call_seq = [0]


def _vis_seal_callable(value):
    _vis_call_seq[0] += 1
    cid = f"c{_vis_call_seq[0]}"
    _vis_callables[cid] = value
    return {"__vis_callable__": cid}


def __vis_seal__(value):
    """Seal callables and public result data for the process boundary."""
    return _vis_records.encode(value, seal=_vis_seal_callable)


_vis_package = None
_vis_bind_reply = None


def __vis_prepare_extension__(descriptor_json):
    """Normalize a host-validated descriptor before any package code runs."""
    global _vis_package
    _vis_package = _vis_bindings.PackageBindings(_vis_json.loads(descriptor_json))


def _vis_exec_entry(source, filename, attributes):
    token = _vis_bindings.current.set(_vis_package)
    try:
        return __import__("vis_runtime").exec_module(
            globals(),
            "extension",
            source,
            filename,
            flags=__import__("__future__").annotations.compiler_flag,
            attributes=attributes,
        )
    finally:
        _vis_bindings.current.reset(token)


def __vis_load_extension__(source, filename, attributes):
    """Run the entry and discover its declaration in this host binding."""
    global _vis_base, _vis_bind_reply
    if _vis_package is not None:
        _vis_base = _vis_replace(_vis_base, owner=_vis_package.declaration["name"])
    with _vis_binding.bind(
        _vis_replace(_vis_base, session_id=_vis_host.bound_session())
    ):
        if _vis_package is not None:
            _vis_declare._resolve_env(_vis_package.declaration.get("env", ()), _vis_host.declare_env)
        entry = _vis_exec_entry(source, filename, attributes)
        try:
            declaration = _vis_declare.discover(
                entry, resolve_env=_vis_host.declare_env
            )
        except _vis_errors.ExtensionNotFound:
            if _vis_package is not None:
                raise
            spec = _vis_backend.registration["spec"]
            if spec is not None:
                _vis_base = _vis_replace(_vis_base, owner=spec["name"])
        else:
            if _vis_backend.registration["spec"] is not None:
                raise _vis_errors.AmbiguousExtension("Use one extension declaration")
            _vis_base = _vis_replace(
                _vis_base, owner=declaration.name, extension=declaration
            )
            with _vis_binding.bind(_vis_base):
                if _vis_package is not None and declaration._package is not _vis_package:
                    raise TypeError("Bind this package with Extension()")
                spec, callbacks = declaration._declaration()
                _vis_callables.update(callbacks)
                _vis_callables["app_hook"] = __vis_app_hook__
                if _vis_package is None:
                    _vis_backend.registration["spec"] = spec
                else:
                    _vis_bind_reply = declaration._bind_reply()


def __vis_registration__():
    """Return the sealed registration and its package bind reply, if any."""
    if _vis_package is not None:
        return {**_vis_package.normalized, "_bind_reply": _vis_bind_reply}
    return _vis_backend.registration["spec"]


def __vis_app_hook__(app):
    """Run the hook that an app named: find the function again in this namespace.

    A reload ends the process that held the function, so the app gave its name.
    `app["hook"]` is that name; the function gets the other keys.
    """
    app = dict(app)
    ref = app.pop("hook")
    if ref.startswith("vis-json:"):
        hook = _vis_package.app_hooks.get(ref) if _vis_package is not None else None
        if hook is None:
            raise LookupError(f"The loaded package has no app hook {ref!r}")
        return hook(app)
    # The host runs the extension file as the module `<this namespace>__extension`.
    entry = __import__("sys").modules[__name__ + "__extension"]
    hook = _vis_symbols._app_hook_function(ref, vars(entry))
    return hook(app)


def __vis_unseal_host__(value):
    """Answer `value` with every host-callback marker replaced by the host tool.

    The mirror of `__vis_seal__`: a Clojure fn cannot cross either, so the host
    binds it as an ordinary tool in this session and sends the name it bound.
    That name is a global here, which is what makes `printer('...')` — a
    provider's `auth(printer)` — an ordinary call for the extension author.
    """
    if isinstance(value, dict):
        if len(value) == 1 and "__vis_callback__" in value:
            return globals()[value["__vis_callback__"]]
        return {k: __vis_unseal_host__(v) for k, v in value.items()}
    if isinstance(value, list):
        return [__vis_unseal_host__(v) for v in value]
    return value


def __vis_call__(cid, args_json, kwargs_json):
    """Set the binding for sync callbacks and for all tasks they await."""
    binding = _vis_replace(_vis_base, session_id=_vis_host.bound_session(), call=cid)
    with _vis_binding.bind(binding):
        try:
            return __vis_bound_call__(cid, args_json, kwargs_json)
        except ModuleNotFoundError as error:
            from pathlib import Path

            stem = Path(globals()["__file__"]).stem
            if (error.name or "").startswith(stem + ".") and (
                f"'{stem}' is not a package" in str(error)
            ):
                raise ModuleNotFoundError(
                    f"{error}. The entrypoint {stem}.py may hide a package with "
                    f"the same name. Rename the entrypoint to {stem}_bridge.py. "
                    "The public alias can stay unchanged.",
                    name=error.name,
                ) from None
            raise


def __vis_bound_call__(cid, args_json, kwargs_json):
    """Invoke a sealed callable, await its completion, then seal the public result.

    A record argument arrives as its class name and fields; the SDK rebuilds the
    records the callable's annotations declare before the call. An argument that
    does not fit its record fails before the call and names the sha256 of the
    loaded extension source (Blockether/vis#427).
    """
    fn = _vis_callables[cid]
    args = __vis_unseal_host__(_vis_json.loads(args_json))
    kwargs = __vis_unseal_host__(_vis_json.loads(kwargs_json))
    if _vis_package is not None and (keywords := _vis_package.keyword_maps.get(cid)):
        kwargs = keywords(args, kwargs)
    try:
        args, kwargs = _vis_symbols._call_arguments(fn, args, kwargs)
    except _vis_symbols._ArgumentMismatch as error:
        # Name the loaded source, so a caller can tell stale code from a bad value.
        source = globals().get("__vis_source_sha__") or "unknown"
        raise TypeError(f"{error} (extension source sha256 {source[:12]})") from None
    result = fn(*args, **kwargs)
    if _vis_inspect.isawaitable(result):

        async def resolve():
            return await result

        result = _vis_asyncio.run(resolve())
    return __vis_seal__(result)


def __vis_member__(op):
    """Answer `op` with every Python callable in its arguments SEALED.

    A callable cannot cross to Clojure — JSON text crosses — so an argument
    that is one is kept here under an id and sent as its marker, exactly as a
    registration's callables are. `vis.views.ask` hands the host a validator this
    way, and the host calls it back by that id while the extension is parked
    inside the very call that passed it.
    """

    def call(*args):
        return op(*[__vis_seal__(a) for a in args])

    return call


def __vis_typed__(call):
    """Decode the result envelope supplied by the gateway."""

    def typed(tool, args, kwargs):
        value = call(tool, args, kwargs)
        if tool == "bash":
            # The SDK binds the process capability to a synchronous Future.
            return value
        return __vis_as_result__(value)  # noqa: F821

    return typed


# The Python runtime also has internal functions that use the host prefix.
# Only the doors declared by Vis belong to the extension host interface.
_vis_host = _vis_types.SimpleNamespace(
    **{
        name[len("__vis_host_") : -len("__")]: __vis_member__(globals()[name])
        for name in _vis_door_names  # noqa: F821 — supplied by the host.
    }
)
_vis_host.call_tool = __vis_typed__(_vis_host.call_tool)
__vis_page_call__ = _vis_host.page_call


def __vis_session_result__(call):
    """Convert a session read without changing its host authorization."""

    def read(arg):
        return __vis_as_result__(call(arg))  # noqa: F821

    return read


class _VisEmbeddedHostBackend(_VisHostBackend):
    """Report that the embedded engine cannot serve a gateway route."""

    @staticmethod
    def _response(text):
        try:
            return _VisHostBackend._response(text)
        except _vis_errors.GatewayError as error:
            if error.status == 501:
                raise _vis_errors.NotSupported(str(error)) from None
            raise


_vis_host.read_session = __vis_session_result__(_vis_host.read_session)
__vis_host_display__ = True
__import__("vis_results").install(globals())
_vis_backend = _VisEmbeddedHostBackend(_vis_host)
_vis_base = _vis_binding.Binding(
    _vis_backend, "host", owner=globals().get("__vis_extension_label__")
)
_vis_logging.install()
