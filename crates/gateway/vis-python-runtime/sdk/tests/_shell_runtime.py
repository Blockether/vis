"""Exercise the outside process door with the same task reader as the host."""

from typing import cast

from blockether.vis import _outside
from blockether.vis._shell_tool import shell_tool_result

_SHELL_UNSET = object()


def _shell_options(
    command: object, options: dict[str, object], *, jailed: bool = False
) -> dict[str, object]:
    if "op" in options and options["op"] != "attach":
        raise ValueError(
            f"Unknown shell op {options['op']!r}; use 'attach' or omit op."
        )
    attach = "op" in options
    allowed = (
        {"op", "id"}
        if attach
        else {"cwd", "id", "env", "stdin", "is_tty", "is_stdin_open", "args"}
    )
    if jailed and not attach:
        allowed |= {"allow_read_write", "unix_connect"}
    for key, value in options.items():
        if key not in allowed:
            raise TypeError(f"Unknown shell option {key!r}.")
        if key in {"cwd", "id"} and value is not None and not isinstance(value, str):
            raise TypeError(f"shell `{key}` must be a string.")
        if key == "env" and value is not None and not isinstance(value, dict):
            raise TypeError("shell `env` must be a dict.")
        if key == "stdin" and value in ("null", "tty"):
            raise ValueError("shell `stdin` is data; for a terminal, use is_tty=True.")
        if key in {"allow_read_write", "unix_connect"} and value is not None:
            paths = [value] if isinstance(value, str) else value
            if not isinstance(paths, (list, tuple)) or not all(
                isinstance(path, str) and path.strip() for path in paths
            ):
                raise TypeError(f"shell `{key}` must contain non-blank path strings.")
    if attach:
        if command is not _SHELL_UNSET:
            raise TypeError('shell op "attach" takes no command.')
        shell_id = cast(str, options.get("id") or "")
        if not shell_id.strip():
            raise TypeError('shell op "attach" requires a non-blank id.')
    else:
        if not isinstance(command, str):
            raise TypeError("shell requires a string command.")
        if not command.strip():
            raise ValueError("shell needs a non-blank command.")
        options = {"command": command, **options}
    return options


def start(command=_SHELL_UNSET, **options):
    return shell_tool_result(
        _outside.shell(_shell_options(command, options)),
        _outside.shell_task,
        is_tool=False,
    )


def start_jailed(command=_SHELL_UNSET, **options):
    return _outside.jailed_shell(_shell_options(command, options, jailed=True))


def attach(id, *, is_jailed=False):
    if is_jailed:
        return _outside.jailed_shell({"op": "attach", "id": id})
    return start(op="attach", id=id)
