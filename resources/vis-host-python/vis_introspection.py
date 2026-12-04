"""Discovery for the sandbox: `apropos(pattern)` and `doc(target)`.

The corpus belongs to the HOST. Every documentation page, every skill and every
tool's contract lives there. The host reads the corpus on each call, so an edit
made mid-session answers with its current text. Only THIS side knows what the
session can actually reach. That is which globals are callable, which modules
were published, what its own `def`s say, and the prose on a live object.

So this side gathers the facts, and the host merges them. The host resolves
authoritative pages first. Live prose is available only for objects already in
the session. Discovery does not import modules.
"""

#: Names that are globals but not tools: the async runtime a block imports, and
#: Python's own builtins, which a TOOL-discovery surface must never list.
NON_TOOLS = frozenset({"asyncio"})


def _ask(namespace, tool, args):
    """Use the standard synchronous host binding; preserve catchable host errors."""
    return namespace[tool](*args)


def shim_signatures(namespace, names):
    """Read the complete signature of each installed shim."""
    import inspect

    signatures = {}
    for name in names:
        fn = namespace.get(name)
        if callable(fn):
            signatures[name] = str(inspect.signature(fn))
    return signatures


def install_shim_docs(namespace, pages):
    """Install the host pages and their parts in the discovery tables."""
    columns = {"docs": "text", "calls": "call", "keys": "params", "results": "result"}
    for table, field in columns.items():
        namespace.setdefault(f"__vis_{table}__", {}).update(
            (name, page[field]) for name, page in pages.items() if page.get(field)
        )
    kinds = namespace.setdefault("__vis_kinds__", {})
    for name, page in pages.items():
        namespace[name].__doc__ = page["rendered"]
        kinds[name] = "function"


def _tables(namespace, columns):
    """Read the requested host metadata as plain dicts."""
    out = {}
    for key in columns:
        table = namespace.get(f"__vis_{key}__")
        out[key] = dict(table) if isinstance(table, dict) else {}
    return out


def _called(namespace, name):
    """The dict a zero-argument runtime helper answers, `{}` when it cannot."""
    fn = namespace.get(name)
    if not callable(fn):
        return {}
    try:
        value = fn()
    except BaseException:
        return {}
    return dict(value) if isinstance(value, dict) else {}


def _names(namespace):
    """Every callable this session can reach, plus the modules it published."""
    builtins_mod = namespace.get("__builtins__")
    builtin_names = set(dir(builtins_mod)) if builtins_mod is not None else set()
    found = set()
    for name, value in list(namespace.items()):
        if name.startswith("_") or name in builtin_names or name in NON_TOOLS:
            continue
        if callable(value):
            found.add(name)
    published = namespace.get("__vis_shims__")
    if isinstance(published, (list, tuple, set)):
        found.update(str(n) for n in published)
    return sorted(found)


def _facts(namespace, *, full_page):
    columns = ("docs", "kinds")
    if full_page:
        columns += ("calls", "sigs", "keys", "results")
    facts = _tables(namespace, columns)
    facts["names"] = _names(namespace)
    facts["def_docs"] = _called(namespace, "__vis_def_docs__")
    if full_page:
        facts["def_calls"] = _called(namespace, "__vis_def_calls__")
    return facts


def _live_facts(namespace, target):
    """Read an already bound object without imports or dynamic member lookup."""
    import inspect
    import types

    parts = target.split(".")
    obj = namespace.get(parts[0])
    if obj is None:
        return None
    for name in parts[1:]:
        obj = inspect.getattr_static(obj, name, None)
        if type(obj) in (staticmethod, classmethod):
            obj = obj.__func__
        if obj is None:
            return None
    if type(obj) in (
        types.FunctionType,
        types.BuiltinFunctionType,
        type,
        types.ModuleType,
    ):
        doc = obj.__doc__
    else:
        doc = inspect.getattr_static(obj, "__doc__", None)
    if not isinstance(doc, str):
        return None
    facts = {"doc": doc}
    if type(obj) in (types.FunctionType, types.BuiltinFunctionType):
        try:
            facts["signature"] = str(
                inspect.signature(obj, follow_wrapped=False, eval_str=False)
            )
        except (TypeError, ValueError):
            pass
    return facts


class _AproposResults(list):
    def __init__(self, rows, text=None):
        super().__init__(rows)
        self._text = text
        self._original = tuple(self)

    def __repr__(self):
        if self._text is not None and tuple(self) == self._original:
            return self._text
        return list.__repr__(self)


def install(namespace):
    """Bind `apropos` and `doc` into `namespace`, closing over it.

    A module's own globals are not the session's globals, so the caller hands in
    the namespace. The module does not look it up: one interpreter holds many
    sessions, and each session answers for what IT can reach.
    """

    def apropos(pattern=""):
        reply = _ask(
            namespace,
            "__vis_apropos__",
            [_facts(namespace, full_page=False), "" if pattern is None else str(pattern)],
        )
        items = []
        for row, text in zip(reply["value"], reply["row_displays"], strict=True):
            value = item(row["kind"], row["name"], row["body"])
            value._display = text
            items.append(value)
        return _AproposResults(items, reply["__vis_display__"])

    def doc(target=None):
        # A handle object names its own page: its `name` can be a child handle.
        name = getattr(type(target), "__vis_doc_name__", None)
        name = name(target) if callable(name) else getattr(target, "name", None)
        if name is None:
            name = getattr(target, "__name__", target)
        name = "" if name is None else str(name)
        facts = _facts(namespace, full_page=True)
        return _ask(namespace, "__vis_doc__", [facts, name, _live_facts(namespace, name)])

    class item(namespace["__vis_AproposItem__"]):
        def __repr__(self):
            return getattr(self, "_display", None) or super().__repr__()

        def __reduce__(self):
            return tuple, (tuple(self),)

    namespace["apropos"] = apropos
    namespace["doc"] = doc
    return ["apropos", "doc"]
