def __vis_install_file__():
    from base64 import b64decode, b64encode
    from contextlib import ExitStack, contextmanager
    from errno import EACCES, EPERM, EROFS
    from hashlib import sha256
    from os import fchmod, fdopen, fspath, fstat, replace
    from pathlib import Path
    from re import match
    from stat import S_IMODE
    from tempfile import mkstemp

    from vis_results import page as _page

    g = globals()
    exceptions = {
        TypeError,
        ValueError,
        FileNotFoundError,
        IsADirectoryError,
        PermissionError,
        OSError,
        NotADirectoryError,
        RuntimeError,
    }
    exceptions = {cls.__name__: cls for cls in exceptions}

    def _path_arg(path):
        try:
            spelling = fspath(path)
            if not isinstance(spelling, str):
                raise TypeError
        except TypeError:
            # Match pathlib without calling __fspath__ a second time.
            raise TypeError(
                "argument should be a str or an os.PathLike object "
                f"where __fspath__ returns a str, not {type(path).__name__!r}"
            ) from None
        spelling = str.__str__(spelling)
        home = match(r"^(?:\./+)*(~[^/]*)(?=/|$)", spelling)
        if home:
            spelling = str(Path(home[1]).expanduser()) + spelling[home.end() :]
        return spelling

    @contextmanager
    def _source(read):
        path, cap = read["path"], read["limit"]
        writable = read["mode"] == "write"
        target = Path(path)
        info = {"path": path, "input": read["input"], "name": target.name, "size": None}
        local_error = None
        original = resolved = identity = None
        with ExitStack() as stack:
            try:
                file = stack.enter_context(target.open("r+b" if writable else "rb"))
                resolved = target.resolve(strict=True) if writable else None
                attrs = fstat(file.fileno())
                identity = _identity(attrs)
                if writable and not _still_named(target, resolved, identity):
                    raise RuntimeError(
                        f"{target}: file changed during the call; no edit was written."
                    )
                size = attrs.st_size
                original = file.read(size + 1) if size <= cap else None
                if original is not None and size < len(original) <= cap:
                    original += file.read(cap + 1 - len(original))
                if original is None or len(original) > cap:
                    info.update(state="large", size=max(attrs.st_size, cap + 1))
                    original = None
                else:
                    info.update(state="ok", size=len(original), data=_encode(original))
            except (TypeError, ValueError, OSError, RuntimeError) as error:
                local_error = error
                if info["path"] is not None and isinstance(error, FileNotFoundError):
                    info.update(state="missing")
                elif info["path"] is not None and isinstance(error, IsADirectoryError):
                    info.update(state="directory")
                else:
                    kind = type(error).__name__
                    info.update(
                        state="error",
                        error={
                            "kind": kind if kind in exceptions else "OSError",
                            "message": str(error),
                        },
                    )
            yield (
                {"__vis_file__": info},
                (original, resolved, identity, file if original is not None else None),
                local_error,
            )

    def _encode(data):
        return {"__vis_bytes__": b64encode(data).decode("ascii")}

    def _call(request, errors, local_error=None):
        reply = __vis_file_call__(request)  # noqa: F821
        if "__vis_edit_error__" in reply:
            raise errors[reply["__vis_edit_error__"]]
        if "__vis_file_error__" in reply:
            error = reply["__vis_file_error__"]
            if isinstance(local_error, exceptions[error["kind"]]):
                raise local_error
            raise exceptions[error["kind"]](error["message"])
        return reply

    def _save_error(errors, error):
        index = len(errors)
        errors.append(error)
        return {"__vis_edit_error__": index}

    def _argument(value, errors):
        try:
            if value is None or type(value) is bool:
                return value
            if isinstance(value, int):
                return int.__int__(value)
            if isinstance(value, str):
                return str.__str__(value)
            if isinstance(value, (list, tuple)):
                return [_argument(item, errors) for item in value]
            # Opaque values have no scalar or array representation in this protocol.
            return False
        except BaseException as error:
            return _save_error(errors, error)

    def _file_call(tool, path, args, errors, read_changes=None):
        pending = {"__vis_file_pending__": True}
        request = {"tool": tool, "args": [pending, *args], "kwargs": None}
        _call(request, errors)
        pending["path"] = _path_arg(path)
        read = _call(request, errors)["__vis_read__"]
        with _source(read) as (source, snapshot, error):
            request["args"][0] = source
            reply = _call(request, errors, error)
            if reply.get("__vis_edit_arguments__"):
                request["args"][1] = {
                    "__vis_edit_pairs__": _edit_changes(read_changes, errors)
                }
                reply = _call(request, errors)
            if "__vis_write__" in reply:
                _commit(reply["__vis_write__"], source, snapshot)
                return reply["value"]
            return reply

    def show(path, start=1, end=None, *, limit=250):
        errors = []
        opts = {
            name: _argument(value, errors)
            for name, value in (("start", start), ("limit", limit), ("end", end))
        }
        return _page(g, _file_call("show", path, [opts], errors))

    def _edit_changes(changes, errors):
        rows = []
        # A blocking iterator can still delay this request before the host checks its rows.
        try:
            for pair in changes:
                rows.append(_argument(pair, errors))
        except BaseException as error:
            rows.append(_save_error(errors, error))
        return rows

    def _identity(attrs):
        return attrs.st_dev, attrs.st_ino

    def _still_named(path, target, identity):
        try:
            return (
                path.resolve(strict=True) == target
                and _identity(target.lstat()) == identity
            )
        except (OSError, RuntimeError):
            return False

    def _atomic_write(target, data, verify):
        fd, tmp = mkstemp(prefix=".vis-edit-", suffix=".tmp", dir=target.parent)
        try:
            with fdopen(fd, "wb") as out:
                out.write(data)
                out.flush()
                fchmod(out.fileno(), S_IMODE(verify().st_mode))
                replace(tmp, target)
        finally:
            Path(tmp).unlink(missing_ok=True)

    def _commit(write, source, snapshot):
        original, target, identity, file = snapshot
        if original is None or write["path"] != source["__vis_file__"]["path"]:
            raise RuntimeError("The write path was not sent by this call.")
        path = Path(write["path"])
        changed = RuntimeError(
            f"{path}: file changed during the call; no edit was written."
        )
        if write["expect"] != sha256(original).hexdigest() or not _still_named(
            path, target, identity
        ):
            raise changed
        data = b64decode(write["data"]["__vis_bytes__"], validate=True)

        def verify():
            file.seek(0, 2)  # Discard data from the first read.
            file.seek(0)
            if sha256(file.read(len(original) + 1)).hexdigest() != write[
                "expect"
            ] or not _still_named(path, target, identity):
                raise changed
            return fstat(file.fileno())

        try:
            _atomic_write(target, data, verify)
        except OSError as error:
            if not isinstance(error, PermissionError) and error.errno not in (
                EACCES,
                EPERM,
                EROFS,
            ):
                raise
            # An exact-file grant can forbid the temporary file. The check and the write are not atomic.
            verify()
            file.seek(0)
            file.write(data)
            file.truncate()

    def edit(path, old, new=None):
        pending = None
        if new is None:
            if isinstance(old, (list, tuple)) and old:
                pending = old
            old = False
        elif type(old) is not str or type(new) is not str:
            pending = [(old, new)]
            new = None
        if pending is not None:
            old = {"__vis_edit_arguments__": True}
        reply = _file_call("edit", path, [old, new], [], read_changes=pending)
        return g["__VisResultStr__"](reply["value"])

    g.update(show=show, edit=edit)


__vis_install_file__()
del __vis_install_file__
