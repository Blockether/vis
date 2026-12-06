"""Exercise the shipped TUI on a real PTY with a hermetic gateway stub."""

import base64
import errno
import fcntl
import json
import os
import pty
import re
import select
import signal
import struct
import sys
import tempfile
import termios
import time
import urllib.request
import zlib
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path


def win32_key(vk, char, control_keys=0):
    """Press and release one key as Windows Terminal reports it in win32-input-mode."""
    return b"".join(
        f"\x1b[{vk};0;{char};{down};{control_keys};1_".encode() for down in (1, 0)
    )


def win32_text(text):
    """Type lowercase letters as win32-input-mode key reports."""
    return b"".join(win32_key(ord(c.upper()), ord(c)) for c in text.decode())


# Shift goes down, Enter is pressed and released with Shift held (16), Shift goes up.
WIN32_SHIFT_ENTER = (
    b"\x1b[16;42;0;1;16;1_" + win32_key(13, 13, 16) + b"\x1b[16;42;0;0;0;1_"
)


def png_size_and_color(png):
    """The pixel size of `png` and the dominant channel of its first pixel."""
    assert png[:8] == b"\x89PNG\r\n\x1a\n"
    width, height, depth, kind = struct.unpack(">IIBB", png[16:26])
    assert depth == 8 and kind in (2, 6), (depth, kind)
    pos, idat = 8, b""
    while pos < len(png):
        (length,) = struct.unpack(">I", png[pos : pos + 4])
        if png[pos + 4 : pos + 8] == b"IDAT":
            idat += png[pos + 8 : pos + 8 + length]
        pos += 12 + length
    # Every PNG filter leaves the first pixel of the first row as it is.
    red, _, blue = zlib.decompress(idat)[1:4]
    return (width, height), "red" if red > blue else "blue"


def check_resize(binary, home, gateway, mode=None):
    """Exercise production rendering and input on a controlling terminal."""
    model_key = mode if mode in ("c", "m") else None
    clipboard_mode = (
        "osc52" if mode == "prose" else mode if mode in ("osc52", "clip.exe") else None
    )
    theme_mode = mode in ("theme", "theme-restart")
    newline_mode = mode in ("newline", "newline-wt")
    config_file = Path(home) / ".vis/tui/config.json"
    clipboard_file = Path(home) / "clipboard.bin"
    if clipboard_mode:
        # Deterministic helper boundary: inspect clip.exe stdin without changing
        # the host clipboard. Actual Windows clipboard integration is not simulated.
        helpers = Path(home) / "helpers"
        helpers.mkdir()
        for name in ("pbcopy", "wl-copy", "xclip", "xsel", "clip.exe"):
            helper = helpers / name
            body = (
                'exec /bin/cat > "$VIS_TEST_CLIPBOARD"'
                if name == clipboard_mode == "clip.exe"
                else "exit 1"
            )
            helper.write_text(f"#!/bin/sh\n{body}\n")
            helper.chmod(0o755)
    rows, cols = 24, 80
    pid, master = pty.fork()
    if pid == 0:
        fcntl.ioctl(0, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))
        os.environ["TERM"] = "xterm-256color"
        os.environ["HOME"] = home
        os.environ["VIS_HOME"] = str(Path(home) / ".vis")
        if mode == "images":
            os.environ["TERM_PROGRAM"] = "kitty"
            os.environ.pop("TMUX", None)
            os.environ.pop("STY", None)
        if clipboard_mode:
            os.environ["PATH"] = f"{helpers}:{os.environ.get('PATH', '')}"
            os.environ["VIS_TEST_CLIPBOARD"] = str(clipboard_file)
            os.environ.pop("TMUX", None)
            os.environ.pop("STY", None)
        if mode == "newline-wt":
            os.environ["WT_SESSION"] = "0f9a8b7c-0000-4000-8000-000000000000"
        elif newline_mode:
            os.environ.pop("WT_SESSION", None)
        os.execv(
            binary,
            [
                binary,
                "--gateway",
                gateway,
                "--gateway-token",
                "resize-test",
                "--session-id",
                "00000000-0000-0000-0000-000000000001",
            ],
        )
    pending = b""
    cursor_row, cursor_col = 1, 1
    sequence = re.compile(rb"\x1b\[([0-9;?]*)([ -/]*)([@-~])")
    output = b""

    def token_colors():
        """The truecolor foreground each marker token was last painted with."""
        foreground = None
        colors = {}
        end = 0
        for match in sequence.finditer(output):
            text = output[end : match.start()]
            for token in (b"vis_identifier_marker", b"vis_string_marker"):
                if token in text:
                    colors[token] = foreground
            params, _, command = match.groups()
            if command == b"m":
                values = params.split(b";")
                for i, value in enumerate(values):
                    if value == b"38" and values[i + 1 : i + 2] == [b"2"]:
                        foreground = tuple(values[i + 2 : i + 5])
                        break
                    if value == b"38" and values[i + 1 : i + 2] == [b"5"]:
                        foreground = tuple(values[i + 2 : i + 3])
                        break
                else:
                    if params in (b"", b"0", b"39"):
                        foreground = None
            end = match.end()
        return colors

    def screen_lines():
        """Reconstruct absolute-positioned writes, including delta frames."""
        row, col, end = 1, 1, 0
        cells = {}
        for match in sequence.finditer(output + b"\x1b[m"):
            for char in output[end : match.start()].decode("utf-8", errors="replace"):
                if char == "\r":
                    col = 1
                elif char == "\n":
                    row += 1
                elif char.isprintable():
                    cells[row, col] = char
                    col += 1
            params, _, command = match.groups()
            if command in (b"H", b"f"):
                values = params.split(b";")
                row = int(values[0] or 1)
                col = int(values[1] or 1) if len(values) > 1 else 1
            elif command == b"J" and params == b"2":
                cells.clear()
            end = match.end()
        return {
            r: "".join(cells.get((r, c), " ") for c in range(1, cols + 1))
            for r in range(1, rows + 1)
        }

    def text_position(text):
        # Copy targets begin with ASCII, before the fixture's wide characters.
        for row, line in screen_lines().items():
            col = line.find(text.decode())
            if col >= 0:
                return row, col + 1
        raise AssertionError(f"Missing copy target: {text!r}")

    def clipboard_matches(text):
        if clipboard_mode == "clip.exe":
            expected = b"\xff\xfe" + text.encode("utf-16le")
            return clipboard_file.exists() and clipboard_file.read_bytes() == expected
        expected = b"\x1b]52;c;" + base64.b64encode(text.encode()) + b"\x07"
        return expected in output

    def await_bottom(
        timeout,
        highlighting=False,
        text=None,
        copied=None,
        background=None,
        idle=False,
        ready=None,
    ):
        nonlocal pending, cursor_row, cursor_col, output
        deadline = time.monotonic() + timeout
        seen_rows = set()
        while time.monotonic() < deadline:
            if ready is not None and ready.done():
                return ready.result()
            if (
                background is not None
                and b"\x1b]11;rgb:" + background + b"\x07" in output
            ):
                return
            if copied is not None and clipboard_matches(copied):
                return
            if text is not None and any(
                text.decode() in line for line in screen_lines().values()
            ):
                return
            colors = token_colors()
            if (
                highlighting
                and len(colors) == 2
                and None not in colors.values()
                and len(set(colors.values())) == 2
            ):
                return
            if not select.select([master], [], [], 0.1)[0]:
                continue
            try:
                chunk = os.read(master, 65536)
            except OSError as error:
                if error.errno == errno.EIO:
                    raise AssertionError(
                        "native TUI exited before resize repaint"
                    ) from error
                raise
            if not chunk:
                raise AssertionError(
                    f"native TUI closed its terminal: {pending[-2000:]!r}"
                )
            pending += chunk
            output = (output + chunk)[-(1048576 if mode == "images" else 131072) :]
            consumed = 0
            for match in sequence.finditer(pending):
                params, _, command = match.groups()
                if command in (b"H", b"f"):
                    values = params.split(b";")
                    cursor_row = int(values[0] or 1)
                    cursor_col = int(values[1] or 1) if len(values) > 1 else 1
                    if cursor_row <= rows:
                        seen_rows.add(cursor_row)
                    cursor_row = min(rows, cursor_row)
                    cursor_col = min(cols, cursor_col)
                elif command == b"n" and params == b"6":
                    os.write(master, f"\x1b[{cursor_row};{cursor_col}R".encode())
                consumed = match.end()
            pending = pending[consumed:][-4096:]
            if (
                copied is None
                and text is None
                and not highlighting
                and background is None
                and not idle
                and ready is None
                and rows in seen_rows
            ):
                return
        if idle:
            return
        if ready is not None:
            raise AssertionError("The gateway did not receive the model PATCH.")
        if background is not None:
            sent_backgrounds = re.findall(rb"\x1b]11;rgb:([^\x07]+)\x07", output)
            raise AssertionError(
                f"native TUI did not apply background {background!r}; "
                f"sent={sent_backgrounds!r}; "
                f"config={json.loads(config_file.read_text()) if config_file.exists() else None}; "
                f"screen={screen_lines()}"
            )
        if copied is not None:
            captured = clipboard_file.read_bytes() if clipboard_file.exists() else b""
            raise AssertionError(
                f"Native {clipboard_mode} did not copy {copied!r}; "
                f"helper bytes={captured!r}; terminal={output[-2000:]!r}"
            )
        if text is not None:
            raise AssertionError(
                f"native TUI did not respond with {text!r} within {timeout}s; "
                f"terminal={sequence.sub(b'', output)[-2000:]!r}"
            )
        if highlighting:
            raise AssertionError(
                f"native Python syntax colors are missing or identical: {token_colors()}"
            )
        raise AssertionError(
            f"no repaint at row {rows} after resize to {cols}x{rows}; painted rows: {sorted(seen_rows)}"
        )

    try:
        await_bottom(20)
        print("initial 80x24 painted", flush=True)
        if mode == "prose":
            original = (
                "A quiet paragraph can become much more comfortable when its lines share "
                "a reasonably even rhythm of spaces instead of alternating between very tight "
                "and very loose arrangements."
            )
            layouts = []
            for rows, cols in [(24, 80), (45, 32), (35, 68), (35, 100)]:
                if layouts:
                    output = b""
                    fcntl.ioctl(
                        master,
                        termios.TIOCSWINSZ,
                        struct.pack("HHHH", rows, cols, 0, 0),
                    )
                    await_bottom(8)
                await_bottom(8, text=b"arrangements.")
                screen = screen_lines()
                first_row = next(
                    row
                    for row, line in screen.items()
                    if re.search(r"A +quiet +paragraph", line)
                )
                last_row = next(
                    row for row, line in screen.items() if "arrangements." in line
                )
                lines = [
                    re.sub(r"^[^A-Za-z]*|[^A-Za-z.]*$", "", screen[row])
                    for row in range(first_row, last_row + 1)
                ]
                assert " ".join(" ".join(lines).split()) == original, screen
                assert all(len(line) <= cols - 2 for line in lines), lines
                assert not any("   " in line for line in lines), lines
                assert "  " not in lines[-1], lines
                layouts.append(lines)
            assert len(layouts[1]) > len(layouts[-1]), layouts
            assert any("  " in line for lines in layouts for line in lines[:-1]), (
                layouts
            )
            # Copy uses the source paragraph, never the added layout spacing.
            line = screen[first_row]
            col = line.index("A") + 1
            output = b""
            os.write(
                master, f"\x1b[<0;{col};{first_row}M\x1b[<0;{col};{first_row}m".encode()
            )
            await_bottom(8, copied=original)
            print("native Justice prose reflow and copy verified", flush=True)
            return
        if mode == "images":
            # #257: inspect the actual native Kitty stream across both image boxes.
            await_bottom(1, idle=True)
            os.write(master, b"\x1b[<64;20;8M" * 30)
            await_bottom(1, idle=True)
            for _ in range(25):
                os.write(master, b"\x1b[<65;20;8M")
                await_bottom(0.2, idle=True)
            uploads, placed, placement_owners = {}, {}, {}
            upload_sizes, visible_colors = set(), set()
            saw_both = False
            deletes = 0
            upload_id, payload = None, b""
            for match in re.finditer(rb"\x1b_G([^\x1b]*)\x1b\\|\x1b8", output):
                command = match.group(1)
                if command is None:
                    # End of a graphics frame: departed placements are gone now.
                    saw_both |= len(set(placed.values())) == 2
                    continue
                head, _, data = command.partition(b";")
                fields = dict(
                    item.split(b"=", 1) for item in head.split(b",") if b"=" in item
                )
                action = fields.get(b"a")
                if action == b"t":
                    upload_id, payload = int(fields[b"i"]), b""
                if upload_id is not None and (action == b"t" or b"m" in fields):
                    payload += data
                    if fields.get(b"m", b"0") == b"0":
                        png = base64.b64decode(payload, validate=True)
                        size, color = png_size_and_color(png)
                        uploads[upload_id] = size + (color,)
                        upload_sizes.add(size)
                        upload_id = None
                elif action == b"p":
                    image_id, placement_id = int(fields[b"i"]), int(fields[b"p"])
                    assert image_id in uploads, f"Placement without upload: {fields}"
                    previous_owner = placement_owners.setdefault(placement_id, image_id)
                    assert previous_owner == image_id, "Two images share a placement ID"
                    width, height, color = uploads[image_id]
                    assert (
                        int(fields.get(b"y", 0)) + int(fields.get(b"h", height))
                        <= height
                    )
                    assert int(fields.get(b"w", width)) <= width
                    placed[image_id, placement_id] = color
                    visible_colors.add(color)
                elif action == b"d" and fields.get(b"d") == b"i":
                    assert b"p" in fields, "Deletion must target one placement"
                    pair = int(fields[b"i"]), int(fields[b"p"])
                    assert pair in placed, f"Deleting an unknown placement: {pair}"
                    del placed[pair]
                    deletes += 1
                elif action == b"d" and fields.get(b"d") == b"I":
                    image_id = int(fields[b"i"])
                    uploads.pop(image_id, None)
                    assert all(pair[0] != image_id for pair in placed)
                elif action == b"d" and fields.get(b"d") == b"A":
                    placed.clear()
                    uploads.clear()
            # The image table cuts every thumbnail to one cell box (red first, blue second).
            assert visible_colors == {"red", "blue"}, visible_colors
            assert len(upload_sizes) == 1, f"Thumbnails differ in size: {upload_sizes}"
            assert saw_both, "Never placed both images in a viewport transition"
            assert deletes, "Scrolling did not remove departed placements"
            assert "blue" in placed.values(), "Second image is blank after scrolling"
            print("native Kitty image scrolling verified", flush=True)
            return
        if theme_mode:
            initial_bg = b"1a/1b/26" if mode == "theme" else b"0c/0e/12"
            await_bottom(8, background=initial_bg)
            if mode == "theme-restart":
                print("native theme restored after restart", flush=True)
                return
            output = b""
            await_bottom(8, text=b"Show Python syntax.")
            os.write(master, b"\x18p")
            await_bottom(8, text=b"Command Palette")
            os.write(master, b"Settings")
            await_bottom(8, text=b"Open all settings")
            os.write(master, b"\r")
            await_bottom(8, text=b"Search settings")
            os.write(master, b"Theme")
            await_bottom(8, text=b"tokyonight-night")
            os.write(master, b"\r")
            # The picker starts on the saved theme. Move past Tokyo Night Storm.
            os.write(master, b"\x1b[B\x1b[B")
            await_bottom(8, text=b"vis-dark")
            output = b""
            os.write(master, b"\r")
            await_bottom(8, background=b"0c/0e/12")
            saved = json.loads(config_file.read_text())
            assert saved["theme_name"] == "vis-dark", saved
            assert saved["show_code"] is False, saved
            assert "show_python_code" not in saved, saved
            assert saved["unrelated"] == "preserved", saved
            # Clear the search, then close Settings.
            os.write(master, b"\x07\x07theme-live-marker")
            await_bottom(8, text=b"theme-live-marker")
            # The reported reset occurred after a few minutes, without exiting.
            await_bottom(125, idle=True)
            assert json.loads(config_file.read_text())["theme_name"] == "vis-dark"
            assert all(
                color == b"0c/0e/12"
                for color in re.findall(rb"\x1b]11;rgb:([^\x07]+)\x07", output)
            ), "native theme changed while idle"
            output = b""
            rows, cols = 35, 100
            fcntl.ioctl(
                master, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0)
            )
            await_bottom(8)
            assert re.search(rb"(?:\x1b\[|;)48;2;12;14;18(?:m|;)", output), (
                "resize restored the old palette"
            )
            print("native theme persisted through idle and repaint", flush=True)
            return
        if clipboard_mode:
            await_bottom(8, text=b"Copy:")
            # Click the actual user bubble, then drag-select its first word.
            row, col = text_position(b"Copy:")
            output = b""
            os.write(master, f"\x1b[<0;{col};{row}M\x1b[<0;{col};{row}m".encode())
            await_bottom(8, copied="Copy: Zażółć gęślą jaźń 中文 😀")
            # Separate gestures: within 500 ms a second press intentionally
            # selects the whole line. Fast Linux helpers finish inside that window.
            time.sleep(0.6)
            output = b""
            if clipboard_file.exists():
                clipboard_file.unlink()
            os.write(
                master,
                (
                    f"\x1b[<0;{col};{row}M"
                    f"\x1b[<32;{col + 3};{row}M"
                    f"\x1b[<0;{col + 3};{row}m"
                ).encode(),
            )
            await_bottom(8, copied="Copy")
            logs = list((Path(home) / ".vis/logs").glob("*.log"))
            assert logs, "TUI did not create its redirected log"
            assert all(b"\x1b]52;" not in log.read_bytes() for log in logs)
            print(f"native clipboard verified: {clipboard_mode}", flush=True)
            return
        if newline_mode:
            await_bottom(8, text=b"Show Python syntax.")
            # Shift+Enter breaks the draft line in each encoding terminals send for it,
            # then Enter sends the draft as ONE message, which the gateway stub records.
            if mode == "newline-wt":
                requested = [b"\x1b[>4;1m", b"\x1b[?9001h"]
                lines = [b"wtfirst", b"wtsecond"]
                breaks = [WIN32_SHIFT_ENTER]
                enter = win32_key(13, 13)
            else:
                requested = [b"\x1b[>4;1m", b"\x1b[>5u"]
                lines = [b"kitty-line", b"xterm-line", b"konsole-line", b"alt-line"]
                lines.append(b"sent-line")
                # Kitty keyboard protocol, xterm modifyOtherKeys, Konsole, Alt+Enter.
                breaks = [b"\x1b[13;2u", b"\x1b[27;2;13~", b"\x1bOM", b"\x1b\r"]
                enter = b"\r"
            missing = [report for report in requested if report not in output]
            assert not missing, f"native TUI did not request key reports: {missing!r}"
            for index, line in enumerate(lines):
                os.write(master, win32_text(line) if mode == "newline-wt" else line)
                await_bottom(3, text=line)
                if index < len(breaks):
                    os.write(master, breaks[index])
            os.write(master, enter)
            await_bottom(2, idle=True)
            print(f"native Shift+Enter newline verified: {mode}", flush=True)
            return
        for rows, cols in [] if model_key else [(45, 120), (18, 70), (35, 100)]:
            # A partial escape sequence can continue in the next PTY read.
            fcntl.ioctl(
                master, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0)
            )
            # TIOCSWINSZ delivers SIGWINCH to the foreground process group.
            # Do not send a key: resizing alone must wake and repaint the TUI.
            await_bottom(8)
            print(f"resized to {cols}x{rows}", flush=True)
        if model_key:
            await_bottom(8, text=b"vis_identifier_marker")
        else:
            # The Python fence is colored by the built-in highlighter: the string
            # must paint in a different color than the name it is assigned to.
            await_bottom(8, highlighting=True)
            print("native Python syntax colors verified", flush=True)
        if model_key:
            output = b""
            # C-x m opens the Model group: c chooses a model, m cycles to the next.
            os.write(master, b"\x18m" + model_key.encode())
            if model_key == "c":
                await_bottom(8, text=b"Session model")
                os.write(master, b"\x1b[B\r")
            # Keep the PATCH open until the test ends. Check input only after it starts.
            def wait_for_patch():
                with urllib.request.urlopen(f"http://{gateway}/test/model-patch", timeout=10):
                    pass

            with ThreadPoolExecutor(max_workers=1) as worker:
                await_bottom(10, ready=worker.submit(wait_for_patch))
            os.write(master, b"responsive-marker")
            await_bottom(2, text=b"responsive-marker")
            print(
                f"C-x m {model_key}: input responsive during slow model HTTP",
                flush=True,
            )
    finally:
        os.close(master)
        try:
            os.kill(pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        os.waitpid(pid, 0)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="vis-tui-resize-") as home:
        try:
            mode = sys.argv[3] if len(sys.argv) > 3 else None
            if mode == "theme":
                config_file = Path(home) / ".vis/tui/config.json"
                config_file.parent.mkdir(parents=True)
                config_file.write_text(
                    json.dumps(
                        {
                            "theme_name": "tokyonight-night",
                            "show_python_code": False,
                            "unrelated": "preserved",
                        }
                    )
                )
            check_resize(os.path.abspath(sys.argv[1]), home, sys.argv[2], mode)
            if mode == "theme":
                check_resize(
                    os.path.abspath(sys.argv[1]), home, sys.argv[2], "theme-restart"
                )
        except Exception:
            for log in (Path(home) / ".vis/logs").glob("*.log"):
                content = log.read_text()
                for line in content.splitlines()[-3:]:
                    print(line[:2000], file=sys.stderr)
                print(content[-4000:], file=sys.stderr)
            raise
