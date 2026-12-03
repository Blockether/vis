# List directories through the host.


def __vis_install_ls__():
    from os import fsdecode, fspath, PathLike

    from vis_results import page as _page

    g = globals()
    class _Omitted:
        def __init__(self, value):
            self.value = value

        def __repr__(self):
            return repr(self.value)

    def _spec(value):
        if isinstance(value, (str, bytes, PathLike)):
            return fsdecode(fspath(value))
        if isinstance(value, dict) and "path" in value:
            return {**value, "path": _spec(value["path"])}
        return value

    def ls(
        paths=".",
        depth=_Omitted(1),
        is_hidden=_Omitted(False),
        *,
        hidden=_Omitted(None),
        is_ignored=_Omitted(False),
        pattern=_Omitted(None),
        as_paths=_Omitted(False),
        limit=_Omitted(250),
        offset=_Omitted(0),
    ):
        """List directories. Set is_ignored=True to include ignored entries (is_ignored=False by default)."""
        options = dict(depth=depth, is_hidden=is_hidden, hidden=hidden,
                       is_ignored=is_ignored, pattern=pattern, as_paths=as_paths,
                       limit=limit, offset=offset)
        opts = {name: value for name, value in options.items() if type(value) is not _Omitted}
        specs = [_spec(entry) for entry in paths] if isinstance(paths, (tuple, list)) else _spec(paths)
        reply = __vis_ls_page__(specs, opts)  # noqa: F821
        if isinstance(reply, list):
            return reply
        if not isinstance(reply, dict):
            raise RuntimeError(f"ls: the listing bridge returned an invalid reply: {reply!r}")
        return _page(g, reply)

    g["ls"] = ls


__vis_install_ls__()
del __vis_install_ls__
