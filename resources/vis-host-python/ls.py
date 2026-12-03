# List directories through the host.


def __vis_install_ls__():
    import json as _json
    import os as _os

    from vis_results import page as _page

    def _as_path(value):
        """`value` as a filesystem string when it is path-like, else None."""
        if isinstance(value, (str, bytes)) or hasattr(value, "__fspath__"):
            return _os.fsdecode(_os.fspath(value))
        return None

    def _as_spec(entry):
        """One request entry: a path-like becomes its string, a dict keeps its options."""
        path = _as_path(entry)
        if path is not None:
            return path
        if isinstance(entry, dict):
            nested = _as_path(entry.get("path"))
            if nested is not None:
                return {**entry, "path": nested}
        return entry

    def _expanded_root(spec):
        path = spec.get("path") if isinstance(spec, dict) else spec
        return _os.path.expanduser(path) if isinstance(path, str) else None

    def _decoded(payload):
        """Decode the bridge reply. Name the bridge if the reply is not JSON."""
        text = str(payload)
        try:
            return _json.loads(text)
        except ValueError as exc:
            # A bare JSONDecodeError would point at the caller's own `ls(...)`
            # line and throw the answer away, so the boundary names itself.
            raise RuntimeError(
                "ls: the listing bridge answered %s, not JSON (%s): %.200r"
                % (type(payload).__name__, exc, text)
            ) from exc

    def _call(request):
        bridge = globals().get(request["tool"])
        if bridge is None:
            raise RuntimeError("ls: listing bridge not bound in this sandbox")
        [paths] = request["args"]
        return _decoded(
            bridge(_json.dumps({"paths": paths, "opts": request["kwargs"]}))
        )

    def _count(name, value, least, none_ok):
        """`value` as an int of at least `least`; a wrong value names the argument."""
        if value is None and none_ok:
            return None
        if isinstance(value, bool) or not isinstance(value, int) or value < least:
            raise ValueError(
                "ls: %s must be an int >= %d%s, got %r"
                % (name, least, " or None" if none_ok else "", value)
            )
        return value

    class _Default(int):
        pass

    default_limit, default_offset = _Default(250), _Default(0)

    def ls(
        paths=".",
        depth=1,
        is_hidden=False,
        *,
        hidden=None,
        is_ignored=False,
        pattern=None,
        as_paths=False,
        limit=default_limit,
        offset=default_offset,
    ):
        if as_paths and (limit is not default_limit or offset is not default_offset):
            raise ValueError(
                "ls: limit and offset require a text page, not as_paths=True"
            )
        if hidden is not None:
            is_hidden = hidden
        limit = _count("limit", limit, 1, True)
        offset = _count("offset", offset, 0, False)
        path = _as_path(paths)
        one = path is not None
        specs = path if one else [_as_spec(entry) for entry in paths]
        opts = {
            "depth": int(depth),
            "is_hidden": bool(is_hidden),
            "is_ignored": bool(is_ignored),
            "pattern": pattern,
            "home": _os.path.expanduser("~"),
        }
        request = {"tool": "__vis_ls_page__", "args": [specs], "kwargs": opts}
        if as_paths:
            opts["as_paths"] = True
            roots = [specs] if one else specs
            opts["path_roots"] = [_expanded_root(spec) for spec in roots]
            return _call(request)
        opts.update(limit=limit, offset=offset)
        return _page(g, _call(request))

    g = globals()
    g["ls"] = ls


__vis_install_ls__()
del __vis_install_ls__
