"""Discovery for the sandbox: `apropos(pattern)` and `doc(target)`.

The corpus belongs to the HOST. Every documentation page, every skill and every
tool's contract lives there. The host reads the corpus on each call, so an edit
made mid-session answers with its current text. Only THIS side knows what the
session can actually reach. That is which globals are callable, which modules
were published, what its own `def`s say, and the prose on a live object.

So this side gathers the facts, and the host merges them. The host resolves
authoritative pages first. Only a missing page or an undocumented module needs a
second call with live prose. Known pages never trigger speculative Python
imports.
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


def _tables(namespace):
    """The metadata tables the engine seeded, as plain dicts."""
    out = {}
    for key in ("docs", "calls", "sigs", "kinds", "keys", "results"):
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


def _facts(namespace):
    facts = _tables(namespace)
    facts["names"] = _names(namespace)
    facts["def_docs"] = _called(namespace, "__vis_def_docs__")
    facts["def_calls"] = _called(namespace, "__vis_def_calls__")
    return facts


def _live_doc(namespace, target):
    """The prose on the OBJECT itself, which the host has no way to read."""
    reader = namespace.get("__vis_dotted_doc__")
    if not callable(reader) or not target:
        return ""
    try:
        return reader(str(target)) or ""
    except BaseException:
        return ""


class _AproposResults(list):
    def __repr__(self):
        return "\n".join(map(str, self)) if self else "apropos: no matches"


def _item_repr(item):
    return f"{item.type} {item.name} — {item.body}"


def install(namespace):
    """Bind `apropos` and `doc` into `namespace`, closing over it.

    A module's own globals are not the session's globals, so the caller hands in
    the namespace. The module does not look it up: one interpreter holds many
    sessions, and each session answers for what IT can reach.
    """

    def apropos(pattern=""):
        rows = _ask(
            namespace,
            "__vis_apropos__",
            [_facts(namespace), "" if pattern is None else str(pattern)],
        )
        return _AproposResults(
            item(row["kind"], row["name"], row["body"]) for row in rows
        )

    def doc(target=None):
        # A handle object names its own page: its `name` can be a child handle.
        name = getattr(type(target), "__vis_doc_name__", None)
        name = name(target) if callable(name) else getattr(target, "name", None)
        if name is None:
            name = getattr(target, "__name__", target)
        name = "" if name is None else str(name)
        facts = _facts(namespace)
        page = _ask(namespace, "__vis_doc__", [facts, name, None])
        if page is not None:
            return page
        return _ask(namespace, "__vis_doc__", [facts, name, _live_doc(namespace, name)])

    item = namespace["__vis_AproposItem__"]
    item.__repr__ = _item_repr
    namespace["apropos"] = apropos
    namespace["doc"] = doc
    return ["apropos", "doc"]
