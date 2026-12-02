"""Show and edit UTF-8 files through the sandbox filesystem policy."""


def __vis_install_file__():
    from bisect import bisect_right
    from pathlib import Path
    from re import compile as compile_pattern

    newline = compile_pattern(r"\r\n|\r|\n")
    g = globals()

    def _project_file(path):
        root = g.get("project_root_path")
        return root / path if root is not None and not path.is_absolute() else path

    def _decode(data, path):
        try:
            return data.decode("utf-8")
        except UnicodeDecodeError as exc:
            raise ValueError(f"{path}: not UTF-8 at byte {exc.start}") from exc

    def _lines(text):
        rows = newline.split(text)
        if not rows[-1]:
            rows.pop()
        return rows

    def _numbered(rows, start):
        return (f"{n}│ {row}" for n, row in enumerate(rows, start))

    def _positive(name, value):
        if isinstance(value, bool) or not isinstance(value, int) or value < 1:
            raise ValueError(f"show: {name} must be a positive integer")

    class _FilePage(__VisGrep__):  # noqa: F821
        def __reduce__(self):
            return str, (str(self),)

        def __next__(self):
            if self.next_offset is None:
                raise StopIteration
            return _page(self._path, self._rows, self.next_offset, self._limit)

        def all(self, max_pages=None):
            if max_pages is not None:
                _positive("max_pages", max_pages)
            limit = None if max_pages is None or self._limit is None else self._limit * max_pages
            page = _page(self._path, self._rows, self._start, limit, self._stop)
            rest = f"\n… more lines remain; next starts at {page.next_offset}." if page.is_capped else ""
            return __VisResultStr__(str(page) + rest)  # noqa: F821

    def _page(path, rows, start, limit, stop=None):
        total = len(rows)
        end = min(total, stop) if stop is not None else total
        if limit is not None:
            end = min(end, start + limit - 1)
        region = f"{start}-{end}" if start <= end else "0 lines"
        page = _FilePage("\n".join([f"{path}  {region} of {total}", *_numbered(rows[start - 1 : end], start)]))
        page._path, page._rows, page._start, page._limit = path, rows, start, limit
        page._stop = stop
        page.next_offset = end + 1 if end < total and stop is None else None
        page.is_capped = page.next_offset is not None
        return page

    def show(path, start=1, end=None, *, limit=250):
        """show(path, start=1, end=None, *, limit=250) reads an inclusive 1-based range.

        Returns a path and range header, then numbered UTF-8 lines. Without end,
        read up to limit lines per page; next(page, None) continues, page.all()
        reads the rest. An explicit end selects the whole range without paging.
        """
        _positive("start", start)
        _positive("limit", limit)
        if end is not None:
            _positive("end", end)
            if end < start:
                raise ValueError("show: end must not be less than start")
        path = Path(path).expanduser()
        rows = _lines(_decode(_project_file(path).read_bytes(), path))
        return _page(path, rows, start, limit if end is None else None, end)

    def _match(text, old, index):
        if not old:
            raise ValueError(f"edit: old #{index} is empty (no match checked)")
        start = text.find(old)
        count = int(start >= 0)
        at = start
        while at >= 0:
            at = text.find(old, at + 1)
            count += int(at >= 0)
        if count != 1:
            raise ValueError(f"edit: old #{index}: expected one match, found {count}")
        return start, start + len(old)

    def _edits(text, changes):
        spans = []
        for index, pair in enumerate(changes, 1):
            if not isinstance(pair, (list, tuple)) or len(pair) != 2 or not all(
                isinstance(value, str) for value in pair
            ):
                raise TypeError(f"edit: change #{index} must be an (old, new) pair of strings")
            old, new = pair
            start, end = _match(text, old, index)
            spans.append((start, end, index, new))
        spans.sort()
        for (start, _, index, _), (_, previous_end, previous, _) in zip(spans[1:], spans, strict=False):
            if start < previous_end:
                raise ValueError(f"edit: old #{index} overlaps old #{previous}; one match each")
        return spans

    def _apply(text, spans):
        parts, changed = [], []
        cursor, offset = 0, 0
        for start, end, _, new in spans:
            old = text[start:end]
            parts.extend((text[cursor:start], new))
            if old != new:
                at = start + offset
                changed.append((at, at + len(new)))
            offset += len(new) - (end - start)
            cursor = end
        parts.append(text[cursor:])
        return "".join(parts), changed

    def _preview(text, changed):
        rows = _lines(text)
        starts = [0, *(m.end() for m in newline.finditer(text))]
        output, previous = [], 0
        for start, end in changed:
            first = bisect_right(starts, start)
            last = min(len(rows), bisect_right(starts, max(start, end - 1)))
            for n in range(max(previous + 1, first), last + 1):
                if len(output) == 50:
                    output.append("… more changed lines.")
                    return __VisResultStr__("\n".join(output))  # noqa: F821
                row = rows[n - 1]
                output.append(f"{n}│ {row[:400]}{'…' if len(row) > 400 else ''}")
                previous = n
        return __VisResultStr__("\n".join(output) or "No changed lines to show.")  # noqa: F821

    def edit(path, old, new=None):
        """edit(path, old, new) or edit(path, [(old, new), ...]) edits a UTF-8 file.

        Each old must occur once in the original and must not overlap another old.
        On a match error, nothing is written. Returns a bounded preview of changed
        lines. The file must exist; use Path.write_text to create a file.
        """
        if new is None:
            if not isinstance(old, (list, tuple)) or not old:
                raise TypeError("edit: supply old and new text or a list of (old, new) pairs")
            changes = old
        else:
            changes = [(old, new)]
        path = Path(path).expanduser()
        with _project_file(path).open("r+b") as file:
            original = _decode(file.read(), path)
            result, changed = _apply(original, _edits(original, changes))
            preview = _preview(result, changed)
            if result != original:
                data = result.encode("utf-8")
                file.seek(0)
                file.write(data)
                file.truncate()
        return preview

    g.update(show=show, edit=edit)
    g.setdefault("__vis_docs__", {}).update(show=show.__doc__, edit=edit.__doc__)


__vis_install_file__()
del __vis_install_file__
