"""Read bounded log windows without splitting UTF-8 characters."""

_LOG_PAGE_BYTES = 16384
_LOG_PAGE_CAP_BYTES = 262144


def _tail_start(raw: bytes, end: int, limit: int, count: int) -> int:
    # The byte where the last `count` lines before `end` start, inside the last
    # `limit` bytes. A newline at `end` closes the last line; it does not start an
    # empty line. A window with fewer lines starts at its first byte.
    base = end - min(end, limit)
    index = end - 1 if raw[end - 1 : end] == b"\n" else end
    for _ in range(count):
        index = raw.rfind(b"\n", base, index)
        if index < 0:
            return base
    return index + 1


def _split_bytes(buf: bytes, is_cut: bool) -> tuple[int, int]:
    # The bytes of a split UTF-8 character at the start of `buf` and, when the log
    # continues after `buf`, at its end. A read never answers a part of a character.
    head = 0
    while head < min(len(buf), 3) and buf[head] & 0xC0 == 0x80:
        head += 1
    tail = 0
    index = len(buf) - 1
    while is_cut and index >= 0 and len(buf) - index <= 4:
        byte = buf[index]
        if byte & 0xC0 != 0x80:
            width = (
                2
                if byte & 0xE0 == 0xC0
                else 3
                if byte & 0xF0 == 0xE0
                else 4
                if byte & 0xF8 == 0xF0
                else 1
            )
            if len(buf) - index < width:
                tail = len(buf) - index
            break
        index -= 1
    return head, tail


def _escape_step(mode: str, c: str) -> tuple[str, bool]:
    """Step the escape parser of the engine. Return the next mode and whether `c` shows."""
    if mode in ("osc", "osc-escape"):
        if c == "\x07" or (mode == "osc-escape" and c == "\\"):
            return "plain", False
        return ("osc-escape" if c == "\x1b" else "osc"), False
    if mode == "escape":
        if c == "[":
            return "csi", False
        if c == "]":
            return "osc", False
    if mode in ("escape", "escape-intermediate"):
        if " " <= c <= "/":
            return "escape-intermediate", False
        if "0" <= c <= "~":
            return "plain", False
    if mode == "csi" and "0" <= c <= "?":
        return "csi", False
    if mode in ("csi", "csi-intermediate"):
        if " " <= c <= "/":
            return "csi-intermediate", False
        if "@" <= c <= "~":
            return "plain", False
    if c == "\x1b":
        return "escape", False
    if c == "\x9b":
        return "csi", False
    return "plain", True


def _terminal_text(text: str, before: str = "") -> str:
    """Show log text as the engine does: without escape codes, and a CR starts a redraw.

    `before` is the text just before the window. It sets the escape state, so a window
    that starts inside an escape code does not show the rest of it.
    """
    out: list[str] = []
    frame: list[str] = []
    mode, redraw = "plain", False
    for c in before:
        mode, _ = _escape_step(mode, c)
    for c in text:
        mode, shown = _escape_step(mode, c)
        if not shown:
            continue
        if c == "\r":
            redraw = True
        elif c == "\n":
            out.extend(frame)
            out.append("\n")
            frame.clear()
            redraw = False
        elif (c < " " and c != "\t") or "\x7f" <= c <= "\x9f":
            continue
        else:
            if redraw:
                frame.clear()
                redraw = False
            frame.append(c)
    out.extend(frame)
    return "".join(out)


def _read_log(
    raw: bytes, offset: int | None, limit: int | None, lines: int | None
) -> tuple[str, int, int]:
    """Answer one log window as `(text, start, next)` with the rules of the engine.

    A negative offset reads the last n lines; a positive offset is a byte cursor.
    `lines` is the line window: the last n lines without an offset, the next n lines
    from an offset, and the n lines that end at the offset when it is negative.
    `limit` is the byte size of one read. Without an offset, the read ends at the
    end of the log.
    """
    size = len(raw)
    cap = min(max(_LOG_PAGE_BYTES if limit is None else limit, 1), _LOG_PAGE_CAP_BYTES)
    count = lines or 0
    anchor = size if offset is None or offset < 0 else min(offset, size)
    if count < 0:
        start = _tail_start(raw, anchor, cap, -count)
    elif offset is None:
        start = _tail_start(raw, size, cap, count) if count else max(0, size - cap)
    elif offset < 0:
        start = _tail_start(raw, size, cap, -offset)
    else:
        start = anchor
    buf = raw[start : start + cap]
    head, tail = _split_bytes(buf, start + len(buf) < size)
    keep = max(0, len(buf) - head - tail)
    if count:
        # A line ends at its newline, so the last line of the window is whole.
        end = head
        for _ in range(abs(count)):
            newline = buf.find(b"\n", end, head + keep)
            if newline < 0:
                end = head + keep
                break
            end = newline + 1
        keep = end - head
    if count < 0:
        keep = min(keep, max(0, anchor - start - head))
    # An escape code is short, so the 4 KiB before the window give its state.
    before = raw[max(0, start + head - 4096) : start + head].decode("utf-8", "replace")
    text = _terminal_text(buf[head : head + keep].decode("utf-8", "replace"), before)
    return text, start + head, start + head + keep


def _read_log_window(
    raw: bytes,
    offset: int | None,
    limit: int | None,
    lines: int | None,
    max_pages: int | None,
) -> tuple[str, int, int]:
    """Answer a window in a local test host with no gateway."""
    chunks = []
    while True:
        text, start, end = _read_log(raw, offset, limit, lines)
        chunks.append(text)
        if max_pages is not None and len(chunks) >= max_pages:
            break
        cursor = start if lines is not None and lines < 0 else end
        if cursor == offset or (
            cursor <= 0
            if lines is not None and lines < 0
            else cursor == start or cursor >= len(raw)
        ):
            break
        offset = cursor
    return "".join(chunks), start, end
