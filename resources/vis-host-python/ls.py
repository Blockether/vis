# List directories through the host.


def __vis_install_ls__():
    import json as _json
    import os as _os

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

    def _page(request):
        reply = _call(request)["__vis_page__"]
        page = _LsPage(reply["text"])
        page._request, page._next = request, reply["next"]
        page.next_offset = reply["next_offset"]
        page.is_capped = page._next is not None
        return page

    class _LsPage(__VisGrep__):  # noqa: F821 - the runtime defines this class
        """List one page. Use `next(page)` or `page.all()` to read more."""

        def __reduce__(self):
            # Keep the text in the session snapshot, not the live request.
            return (str, (str(self),))

        def __next__(self):
            if self._next is None:
                raise StopIteration
            return _page(self._next)

        def all(self, max_pages=None):
            """Return this page and the later pages as one text."""
            opts = self._request["kwargs"]
            if max_pages is not None and opts.get("limit", default_limit) is not None:
                max_pages = int(max_pages)
            else:
                max_pages = None
            request = {**self._request, "kwargs": {**opts, "max_pages": max_pages}}
            return __VisResultStr__(str(_page(request)))  # noqa: F821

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
        """List directories as a compact tree STRING. `docs["ls"]` below replaces this text."""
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
        return _page(request)

    g = globals()
    g["ls"] = ls

    docs = g.setdefault("__vis_docs__", {})
    docs["ls"] = (
        "ls(paths='.', depth=1, is_hidden=False, *, hidden=None, is_ignored=False, "
        "pattern=None, as_paths=False, limit=250, offset=0) lists directory contents "
        "from the ignore-aware walk of the host, as a compact printable STRING. "
        "`ls(dir)` gives a `path` header, then the tree."
        "\n\nThe files and closed directories of one directory share one line, "
        "separated by two spaces. Directories come first, then files, each in "
        "alphabetical order. Each open directory follows on its own line as `name/`, "
        "and its children indent two spaces. A closed directory "
        "is `name/ N`, with its child count, or `name/` at the depth limit. A file is `name`, or `name 120k` "
        "from 64k up. A name with whitespace is quoted."
        "\n\nA page shows at most `limit` entries, counted level by level, so the "
        "shallow levels are complete first. `+K more (28 .md, 2 dirs)` ends a directory "
        "that continues on the next page. A capped header shows the directory and file "
        "counts and its range, such as `path  12d 613f  1-250 of 625`. limit=None lists "
        "everything."
        "\n\n`next(r)` gives the next page and raises StopIteration after the last, so "
        "use `next(r, None)` as the sentinel form. `r.pages()` walks the pages with a "
        "bound of 10. `r.all()` gives this page and every later one as one text, without a "
        "bound. `r.all(max_pages=N)` stops after N pages and says so. `r.next_offset` is "
        "where the next page starts, or None."
        "\n\n`ls([dir, ...])` gives one such section per directory, in request order, "
        "separated by a blank line. A path is a str or a pathlib.Path. A batch entry "
        'can also be a per-path spec, such as `{"path": dir, "depth": 2}`, whose '
        "options override the shared ones. Each directory pages on its own, and "
        "`r.next_offset` is then a list with one value per directory."
        "\n\nStart at a known parent, and batch only confirmed directories. One "
        "missing, protected or non-directory path fails the batch with a host tool "
        "error. A missing path names the nearest existing directory. Read files with "
        "Path.read_text()."
        "\n\npattern=None leaves the listing unchanged. A string is a case-sensitive "
        "basename glob (*, ?, [abc], {a,b}), not a regex. It applies at every "
        "requested depth and keeps the ancestors of matches. A per-path spec can "
        "override pattern, and None disables it there. Example: `ls(dir, "
        "pattern='*snapshot*')`."
        "\n\nDotfiles need is_hidden=True (alias: hidden=True). When hidden is not "
        "None, it overrides is_hidden. By default, the listing skips gitignored entries. "
        "is_ignored=True also lists entries that .gitignore, .ignore and the host's "
        "cache rules exclude, such as build output. A per-path spec can set it too."
        "\n\nas_paths=True returns the same walk as a flat list of paths instead of "
        "the tree, in the same order. Each path is the requested path joined with the "
        "entry name, and directories end in '/'. A relative request gives relative "
        "paths, and an absolute or `~` request gives absolute paths. "
        "as_paths does not accept limit or offset. `ls(dir, depth=3, as_paths=True)` gives the "
        "whole file list, ready for grep or Path()."
    )

    # ONE text for one handle: `help(ls)` and `doc("ls")` read the same
    # string, so neither can go stale against the other.
    ls.__doc__ = docs["ls"]


__vis_install_ls__()
del __vis_install_ls__
