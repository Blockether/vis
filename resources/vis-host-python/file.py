def __vis_install_file__():
    from builtins import __dict__ as builtins
    from os import fspath

    from vis_results import page as _page

    g = globals()

    def _path(path):
        try:
            spelling = fspath(path)
            if isinstance(spelling, str):
                return str.__str__(spelling)
        except TypeError:
            pass
        raise TypeError(
            "argument should be a str or an os.PathLike object "
            f"where __fspath__ returns a str, not {type(path).__name__!r}"
        )

    def _wire(value):
        # Do not call user iteration or scalar conversion hooks. Only plain JSON
        # arrays and scalars are part of the portable edit interface.
        kind = type(value)
        if kind in (list, tuple):
            return [_wire(item) for item in value]
        if kind in (str, int, bool) or value is None:
            return value
        return False

    def _call(tool, path, *args):
        path_error = None
        try:
            path = _path(path)
        except Exception as error:
            path, path_error = None, error
        reply = __vis_file_call__(  # noqa: F821
            {"tool": tool, "args": [path, *args], "kwargs": None}
        )
        if "__vis_file_error__" in reply:
            error = reply["__vis_file_error__"]
            # The published file error has only a kind and a message.
            if (
                path_error is not None
                and error["kind"] == "TypeError"
                and error["message"] == "Give a file path string."
            ):
                raise path_error
            raise builtins[error["kind"]](error["message"])
        return reply

    def show(path, start=1, end=None, *, limit=250):
        return _page(g, _call("show", path, _wire(start), _wire(end), {"limit": _wire(limit)}))

    def edit(path, old, new=None):
        reply = _call("edit", path, _wire(old), _wire(new))
        return g["__VisResultStr__"](reply["value"])

    g.update(show=show, edit=edit)


__vis_install_file__()
del __vis_install_file__
