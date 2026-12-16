"""Every error that the SDK raises. ``VisError`` is the base of all of them."""

from __future__ import annotations

from typing import Any

from blockether.vis._contracts import definition

_DECISION_INPUT_LIMIT_CODE = definition("gateway", "decision_input_limit_code")["const"]

__all__ = [
    "VisError",
    "NotBound",
    "NoSession",
    "NoCall",
    "WrongClient",
    "PermissionDenied",
    "ExtensionNotFound",
    "AmbiguousExtension",
    "TransportError",
    "NotSupported",
    "VisTimeout",
    "ProtocolError",
    "GatewayError",
    "StructuredOutputError",
    "InstallError",
    "ViewClosed",
]


class VisError(Exception):
    """Base class of every SDK error."""


class ViewClosed(VisError):
    """The live view this handle drives is no longer open.

    Raised by the next push after the human stopped watching — Escape in the
    terminal, Stop in the app — so an unattended loop ends by itself. A loop
    that would rather finish its own work reads `view.is_interrupted` instead
    and decides.

    `note` is the comment the person left with the stop, when they left one: the
    reason it is being stopped, in their words.
    """

    def __init__(
        self, view_id: str, reason: str | None = None, note: str | None = None
    ) -> None:
        self.view_id = view_id
        self.reason = reason
        self.note = note
        ended = f" ({reason})" if reason else ""
        because = f": {note}" if note else ""
        super().__init__(f"live view {view_id} is no longer open{ended}{because}")


class NotBound(VisError, RuntimeError):
    """No binding: the code runs outside an extension and outside a client block."""


class NoSession(VisError, RuntimeError):
    """The operation needs a session, and none is given or bound."""


class NoCall(VisError, RuntimeError):
    """The operation needs an extension callback (tool, slash command, hook)."""


class WrongClient(VisError, RuntimeError):
    """An object of another client, or a sync call under an async binding (or the reverse)."""


class PermissionDenied(VisError, PermissionError):
    """The engine refused the operation. The message names the missing permission."""

    status: int
    code: str


class ExtensionNotFound(VisError, LookupError):
    """The loader found no module-level ``Extension`` and no entry point."""


class AmbiguousExtension(VisError, LookupError):
    """The loader found more than one module-level ``Extension``."""


class TransportError(VisError, RuntimeError):
    """Connection failed or the client has been closed."""


class VisTimeout(TransportError, TimeoutError):
    """Deadline expired. The remote operation can still be running."""


class NotSupported(VisError, NotImplementedError):
    """This gateway or backend does not support the operation."""


class ProtocolError(TransportError):
    """Peer is incompatible or returned malformed protocol data."""


class GatewayError(VisError, RuntimeError):
    """HTTP failure with a code and, when marked public, the gateway's message.

    Decision input-limit errors also expose ``input_tokens`` and ``max_input_tokens``.
    These are ``None`` when the gateway does not supply valid numeric diagnostics.
    """

    def __init__(
        self,
        status: int,
        code: str,
        *,
        input_tokens: int | None = None,
        max_input_tokens: int | None = None,
        public_message: str | None = None,
        manifest_field: str | None = None,
        allow_legacy_guidance: bool = True,
    ) -> None:
        self.status = status
        self.code = code
        self.input_tokens = input_tokens
        self.max_input_tokens = max_input_tokens
        message = f"Gateway HTTP {status} ({code})"
        if public_message:
            message += f": {public_message}"
        elif allow_legacy_guidance:
            # Older gateways do not mark messages. Use only known codes and fields.
            if code == _DECISION_INPUT_LIMIT_CODE:
                if input_tokens is not None and max_input_tokens is not None:
                    message += (
                        f": Decision input has {input_tokens} tokens; "
                        f"the per-question limit is {max_input_tokens}."
                    )
                else:
                    message += ": Decision input exceeds the per-question token limit."
                message += (
                    " Shorten the state, question instructions or criteria."
                    " Input is not truncated."
                )
            elif (
                status == 400
                and code == "invalid_client_extension"
                and manifest_field
                in (
                    definition("gateway", "error_response")["properties"]["error"][
                        "properties"
                    ]["manifest_field"]["enum"]
                )
            ):
                message += f": Invalid client extension field: {manifest_field}."
            elif status == 400:
                reasons = definition("gateway", "error_response").get(
                    "x-vis-shell-argument-errors", {}
                )
                if reason := reasons.get(code):
                    message += f": {reason}"
        super().__init__(message)


class StructuredOutputError(VisError, ValueError):
    """No valid structured result: a turn did not complete or answers stayed invalid.

    `errors` lists the problems in the last turn as dictionaries. Each has a
    JSONPath-like `path` (`$` is the whole value), a `message` and a `source`. The
    source is `turn`, `answer`, `json`, `schema` or `pydantic`. `attempts` has one
    dictionary per turn. It holds the `turn` record, the final prose `answer` (None when
    absent) and `errors`. `turn` is the last record.

    The message lists the first problems. Messages include short scalar values from the
    answer, but never whole objects or arrays. If the response model sets Pydantic's
    `hide_input_in_errors`, messages include no answer values.
    """

    def __init__(self, reason: str, attempts: list[Any]) -> None:
        from blockether.vis._structured import _problem_lines

        self.attempts: list[Any] = attempts
        self.turn: Any = attempts[-1]["turn"]
        self.errors: list[Any] = attempts[-1]["errors"]
        super().__init__(
            f"{reason} (turn {self.turn.get('turn_id', 'unknown')}, "
            f"status {self.turn.get('status', 'unknown')})"
            f"{_problem_lines(self.errors)}"
        )


class InstallError(VisError, RuntimeError):
    """The SDK could not find or download the Vis engine."""
