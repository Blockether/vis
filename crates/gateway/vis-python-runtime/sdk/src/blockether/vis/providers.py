"""Records for declaring provider endpoints, credentials and usage limits."""

from __future__ import annotations

import inspect
import math
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass, field, fields
from types import MappingProxyType
from typing import Any, ClassVar, Literal, TypeAlias, TypeVar, cast

from blockether.vis._wire import JSONInput, to_wire

__all__ = [
    "ProviderAPIStyle",
    "ProviderCredential",
    "ProviderError",
    "ProviderLimit",
    "ProviderLimitKind",
    "ProviderLimitPrecision",
    "ProviderLimitScope",
    "ProviderLimitSource",
    "ProviderLimitStatus",
    "ProviderLimitWindow",
    "ProviderLimits",
    "ProviderModel",
    "ProviderPreset",
    "ProviderStatus",
    "ProviderWindowKind",
    "ProviderWindowUnit",
]

_ProviderRow = TypeVar("_ProviderRow")


def _freeze_config(value: object) -> Any:
    if isinstance(value, Mapping):
        if not all(isinstance(key, str) for key in value):
            raise TypeError("provider JSON keys must be strings")
        return MappingProxyType(
            {key: _freeze_config(item) for key, item in value.items()}
        )
    if isinstance(value, (tuple, list)):
        return tuple(_freeze_config(item) for item in value)
    if value is None or type(value) in (str, bool, int):
        return value
    if type(value) is float and math.isfinite(value):
        return value
    raise TypeError("provider data must contain portable JSON values")


# Provider vocabularies are pinned to the canonical provider/config JSON in tests.
ProviderAPIStyle: TypeAlias = Literal[
    "anthropic",
    "anthropic-messages",
    "anthropic_messages",
    "claude",
    "messages",
    "openai",
    "openai-chat",
    "openai_chat",
    "openai-compatible",
    "openai_compatible",
    "openai-compatible-chat",
    "openai_compatible_chat",
    "chat",
    "chat-completions",
    "chat_completions",
    "openai-responses",
    "openai_responses",
    "openai-compatible-responses",
    "openai_compatible_responses",
    "responses",
    "gemini",
    "google",
    "google-gemini",
    "google_gemini",
]
ProviderLimitStatus: TypeAlias = Literal[
    "error", "ok", "unauthenticated", "unknown-provider", "unsupported"
]
ProviderLimitScope: TypeAlias = Literal["account", "model", "plan", "workspace"]
ProviderLimitKind: TypeAlias = Literal[
    "credits", "rate", "requests", "sessions", "tokens", "usd"
]
ProviderWindowKind: TypeAlias = Literal["calendar", "lifetime", "rolling"]
ProviderWindowUnit: TypeAlias = Literal[
    "day", "hour", "minute", "month", "week", "year"
]
ProviderLimitPrecision: TypeAlias = Literal["derived", "estimate", "exact", "unknown"]
ProviderLimitSource: TypeAlias = Literal["derived", "local", "provider-api", "static"]


def _provider_text(value: object, name: str, required: bool = False) -> None:
    if value is None and not required:
        return
    if not isinstance(value, str) or (required and not value.strip()):
        raise ValueError(f"{name} must be {'nonblank ' if required else ''}text")


def _provider_bool(value: object, name: str) -> None:
    if type(value) is not bool:
        raise TypeError(f"{name} must be a boolean")


# The provider schema definition and field that own each provider vocabulary.
_PROVIDER_ENUMS = {
    "limits status": ("report", "status"),
    "window kind": ("window", "kind"),
    "window unit": ("window", "unit"),
    "scope": ("limit_row", "scope"),
    "kind": ("limit_row", "kind"),
    "precision": ("limit_row", "precision"),
    "source": ("limit_row", "source"),
}


def _provider_vocabulary(name: str) -> list[str]:
    """The values of one provider vocabulary. The provider and config schemas own them."""
    from blockether.vis import _contracts

    if name == "api_style":
        return _contracts.api_styles()
    definition, field = _PROVIDER_ENUMS[name]
    return _contracts.definition("provider", definition)["properties"][field]["enum"]


def _provider_enum(value: object, name: str) -> None:
    if value is not None and (
        not isinstance(value, str) or value not in _provider_vocabulary(name)
    ):
        raise ValueError(
            f"invalid {name}"
            if name != "api_style"
            else "provider api_style names no wire dialect"
        )


def _provider_number(
    value: int | float | None,
    name: str,
    integer: bool = False,
    minimum: int | float | None = None,
) -> None:
    if value is None:
        return
    if (
        type(value) not in ((int,) if integer else (int, float))
        or (isinstance(value, float) and not math.isfinite(value))
        or (minimum is not None and value < minimum)
    ):
        raise ValueError(f"invalid {name}")


def _provider_mapping(
    value: Mapping[str, JSONInput] | None, name: str, headers: bool = False
) -> Mapping[str, JSONInput] | None:
    if value is None:
        return None
    if not isinstance(value, Mapping):
        raise TypeError(f"{name} must be a mapping")
    if headers and any(not isinstance(v, str) for v in value.values()):
        raise TypeError(f"{name} values must be strings")
    return cast(Mapping[str, JSONInput], _freeze_config(value))


def _provider_extra(record: ProviderPreset | ProviderStatus | ProviderModel) -> None:
    extra = _provider_mapping(record.extra, "extra")
    if extra is not None and {key.replace("-", "_") for key in extra} & {
        f.name for f in fields(record)
    }:
        raise ValueError("provider extra fields must not shadow declared fields")
    object.__setattr__(record, "extra", extra)


def _provider_rows(
    value: object, row_type: type[_ProviderRow], name: str
) -> tuple[_ProviderRow, ...]:
    if (
        not isinstance(value, Sequence)
        or isinstance(value, (str, bytes))
        or any(not isinstance(row, row_type) for row in value)
    ):
        raise TypeError(f"{name} must contain {row_type.__name__} values")
    return cast(tuple[_ProviderRow, ...], tuple(value))


def _provider_wire(value: object) -> JSONInput:
    if isinstance(value, _ProviderValue):
        return value.to_wire()
    if isinstance(value, (tuple, list)):
        return [_provider_wire(row) for row in value]
    return cast(JSONInput, to_wire(value))


class _ProviderValue:
    __slots__ = ()
    __dataclass_fields__: ClassVar[dict[str, Any]]  # Each subclass is a dataclass.

    def to_wire(self) -> dict[str, JSONInput]:
        """Return fresh host data. Declared optional fields are omitted, not null."""
        value: dict[str, JSONInput] = {
            f.name: _provider_wire(getattr(self, f.name))
            for f in fields(self)
            if f.name != "extra" and getattr(self, f.name) is not None
        }
        value.update(
            cast(dict[str, JSONInput], to_wire(getattr(self, "extra", None) or {}))
        )
        return value


@dataclass(frozen=True, slots=True, kw_only=True)
class ProviderPreset(_ProviderValue):
    """Endpoint defaults, not credentials. Opaque API payload keys remain unchanged.

    extra carries additional router settings as JSON, never overriding named fields.
    Use enrich_models_fn for typed model metadata beyond default model names.
    """

    base_url: str | None = None
    api_style: ProviderAPIStyle | None = None
    default_models: Sequence[str] = ()
    responses_path: str | None = None
    llm_headers: Mapping[str, str] | None = field(default=None, repr=False)
    extra_body: Mapping[str, JSONInput] | None = None
    is_hidden: bool | None = None
    extra: Mapping[str, JSONInput] | None = field(default=None, repr=False)

    def __post_init__(self) -> None:
        _provider_text(self.base_url, "base_url")
        _provider_text(self.responses_path, "responses_path")
        _provider_enum(self.api_style, "api_style")
        models = _provider_rows(self.default_models, str, "default_models")
        for model in models:
            _provider_text(model, "default_models", required=True)
        object.__setattr__(self, "default_models", models)
        if self.is_hidden is not None:
            _provider_bool(self.is_hidden, "is_hidden")
        object.__setattr__(
            self,
            "llm_headers",
            _provider_mapping(self.llm_headers, "llm_headers", headers=True),
        )
        object.__setattr__(
            self, "extra_body", _provider_mapping(self.extra_body, "extra_body")
        )
        _provider_extra(self)


@dataclass(frozen=True, slots=True)
class ProviderCredential(_ProviderValue):
    """A usable credential. Tokens and headers are excluded from repr.

    Return None instead when no credential is available.
    """

    token: str = field(repr=False)
    api_url: str | None = None
    api_style: ProviderAPIStyle | None = None
    responses_path: str | None = None
    llm_headers: Mapping[str, str] | None = field(default=None, repr=False)
    source: str | None = None

    def __post_init__(self) -> None:
        _provider_text(self.token, "token", required=True)
        _provider_text(self.api_url, "api_url")
        _provider_text(self.responses_path, "responses_path")
        _provider_text(self.source, "source")
        _provider_enum(self.api_style, "api_style")
        object.__setattr__(
            self,
            "llm_headers",
            _provider_mapping(self.llm_headers, "llm_headers", headers=True),
        )


@dataclass(frozen=True, slots=True)
class ProviderStatus(_ProviderValue):
    """Connection verdict, separate from usage limits. extra is display-only JSON metadata."""

    is_authenticated: bool
    error: str | None = None
    source: str | None = None
    provider_id: str | None = None
    status: str | None = None
    base_url: str | None = None
    label: str | None = None
    config_path: str | None = None
    extra: Mapping[str, JSONInput] | None = field(default=None, repr=False)

    def __post_init__(self) -> None:
        _provider_bool(self.is_authenticated, "is_authenticated")
        for value, name in (
            (self.error, "error"),
            (self.source, "source"),
            (self.provider_id, "provider_id"),
            (self.status, "status"),
            (self.base_url, "base_url"),
            (self.label, "label"),
            (self.config_path, "config_path"),
        ):
            _provider_text(value, name)
        _provider_extra(self)


@dataclass(frozen=True, slots=True)
class ProviderModel(_ProviderValue):
    """Model metadata returned by enrichment. extra keeps additional router fields.

    is_tool_calls_supported and is_tool_call are old names of
    is_tools_supported. is_image_input is an old name of is_vision_supported.
    They still work. A new name wins over its old names.
    """

    name: str
    context: int | None = None
    is_tools_supported: bool | None = None
    is_vision_supported: bool | None = None
    extra: Mapping[str, JSONInput] | None = None
    is_tool_call: bool | None = field(default=None, repr=False, compare=False)
    is_image_input: bool | None = field(default=None, repr=False, compare=False)
    is_tool_calls_supported: bool | None = field(
        default=None, repr=False, compare=False
    )

    def __post_init__(self) -> None:
        _provider_text(self.name, "model name", required=True)
        _provider_number(self.context, "context", integer=True, minimum=1)
        for value, name in (
            (self.is_tools_supported, "is_tools_supported"),
            (self.is_tool_call, "is_tool_call"),
            (self.is_vision_supported, "is_vision_supported"),
            (self.is_image_input, "is_image_input"),
            (self.is_tool_calls_supported, "is_tool_calls_supported"),
        ):
            if value is not None:
                _provider_bool(value, name)
        # A new name wins over its old name.
        if self.is_tools_supported is None:
            older = self.is_tool_calls_supported
            object.__setattr__(
                self,
                "is_tools_supported",
                self.is_tool_call if older is None else older,
            )
        if self.is_vision_supported is None:
            object.__setattr__(self, "is_vision_supported", self.is_image_input)
        object.__setattr__(self, "is_tool_call", None)
        object.__setattr__(self, "is_image_input", None)
        object.__setattr__(self, "is_tool_calls_supported", None)
        _provider_extra(self)


@dataclass(frozen=True, slots=True)
class ProviderLimitWindow(_ProviderValue):
    """The contract's calendar, rolling or lifetime window for one limit."""

    kind: ProviderWindowKind
    unit: ProviderWindowUnit | None = None
    size: int | None = None
    resets_at_ms: int | None = None

    def __post_init__(self) -> None:
        _provider_text(self.kind, "window kind", required=True)
        _provider_enum(self.kind, "window kind")
        _provider_enum(self.unit, "window unit")
        _provider_number(self.size, "window size", integer=True, minimum=1)
        _provider_number(self.resets_at_ms, "resets_at_ms", integer=True)


@dataclass(frozen=True, slots=True)
class ProviderLimit(_ProviderValue):
    """One usage row in contract form.

    Finite measurements keep their original precision.
    """

    id: str
    label: str
    scope: ProviderLimitScope
    kind: ProviderLimitKind
    precision: ProviderLimitPrecision
    source: ProviderLimitSource
    is_unlimited: bool = False
    used: int | float | None = None
    limit: int | float | None = None
    remaining: int | float | None = None
    window: ProviderLimitWindow | None = None
    subject: Mapping[str, JSONInput] | None = None
    note: str | None = None

    def __post_init__(self) -> None:
        _provider_text(self.id, "id", required=True)
        _provider_text(self.label, "label", required=True)
        vocabularies = (
            (self.scope, "scope"),
            (self.kind, "kind"),
            (self.precision, "precision"),
            (self.source, "source"),
        )
        for value, name in vocabularies:
            _provider_text(value, name, required=True)
        for value, name in vocabularies:
            _provider_enum(value, name)
        _provider_bool(self.is_unlimited, "is_unlimited")
        _provider_number(self.used, "used")
        _provider_number(self.limit, "limit")
        _provider_number(self.remaining, "remaining")
        if self.window is not None and not isinstance(self.window, ProviderLimitWindow):
            raise TypeError("window must be a ProviderLimitWindow")
        _provider_text(self.note, "note")
        object.__setattr__(self, "subject", _provider_mapping(self.subject, "subject"))


@dataclass(frozen=True, slots=True)
class ProviderError(_ProviderValue):
    """A limits failure, not an exception carrying a credential."""

    type: str
    message: str
    data: Mapping[str, JSONInput] | None = field(default=None, repr=False)

    def __post_init__(self) -> None:
        _provider_text(self.type, "error type", required=True)
        _provider_text(self.message, "error message", required=True)
        object.__setattr__(self, "data", _provider_mapping(self.data, "error data"))


@dataclass(frozen=True, slots=True, kw_only=True)
class ProviderLimits(_ProviderValue):
    """Usage snapshot. The host fills omitted provider_id and fetched_at_ms values."""

    status: ProviderLimitStatus = "ok"
    limits: Sequence[ProviderLimit] = ()
    rpm: int | None = None
    tpm: int | None = None
    note: str | None = None
    error: ProviderError | None = None
    provider_id: str | None = None
    fetched_at_ms: int | None = None

    def __post_init__(self) -> None:
        _provider_text(self.status, "limits status", required=True)
        _provider_enum(self.status, "limits status")
        object.__setattr__(
            self, "limits", _provider_rows(self.limits, ProviderLimit, "limits")
        )
        _provider_number(self.rpm, "rpm", integer=True, minimum=0)
        _provider_number(self.tpm, "tpm", integer=True, minimum=0)
        _provider_number(self.fetched_at_ms, "fetched_at_ms", integer=True)
        _provider_text(self.note, "note")
        if self.provider_id is not None:
            _provider_text(self.provider_id, "provider_id", required=True)
        if self.error is not None and not isinstance(self.error, ProviderError):
            raise TypeError("error must be a ProviderError")

    def to_wire(self) -> dict[str, JSONInput]:
        """Return the wire dict of these provider limits."""
        value = _ProviderValue.to_wire(self)
        dynamic = {"limits": value.pop("limits")}
        if "note" in value:
            dynamic["note"] = value.pop("note")
        value["dynamic"] = dynamic
        value["static"] = {
            key: value.pop(key) for key in ("rpm", "tpm") if key in value
        }
        return value


def _provider_callback(
    name: str, fn: Callable[..., object] | None
) -> Callable[..., object] | None:
    if fn is None:
        return None
    if (
        not callable(fn)
        or inspect.iscoroutinefunction(fn)
        or inspect.iscoroutinefunction(fn.__call__)
    ):
        raise TypeError(f"Provider {name} must be a synchronous callable")
    arity = {
        "refresh_token_fn": 1,
        "auth_fn": 1,
        "enrich_models_fn": 2,
        "on_selected_fn": 1,
    }.get(name, 0)
    try:
        signature = inspect.signature(fn)
        try:
            signature.bind(*([None] * arity))
        except TypeError:
            if name != "refresh_token_fn":
                raise
            signature.bind()
            arity = 0
    except (TypeError, ValueError):
        raise TypeError(f"Provider {name} has an incompatible signature") from None

    def invoke(*args: object) -> object:
        # Decide arity BEFORE invocation. A body failure must never run a callback twice.
        if name == "refresh_token_fn":
            if len(args) > 1:
                raise TypeError("refresh_token_fn takes at most one rejected token")
            args = (args[0] if args else None,) if arity else ()
        result = fn(*args)
        if inspect.isawaitable(result):
            if inspect.iscoroutine(result):
                result.close()
            raise TypeError(f"Provider {name} returned an awaitable")
        if result is None or name in ("logout_fn", "on_selected_fn"):
            return None
        expected_types: dict[str, type[_ProviderValue]] = {
            "get_token_fn": ProviderCredential,
            "detect_fn": ProviderCredential,
            "refresh_token_fn": ProviderCredential,
            "status_fn": ProviderStatus,
            "limits_fn": ProviderLimits,
        }
        expected = expected_types.get(name)
        if expected is not None:
            if not isinstance(result, expected):
                raise TypeError(
                    f"Provider {name} must return {expected.__name__} or None"
                )
            return result.to_wire()
        if name == "enrich_models_fn":
            return [
                row.to_wire() for row in _provider_rows(result, ProviderModel, name)
            ]
        if name == "auth_prompt_fn":
            return (
                result
                if isinstance(result, str)
                else list(_provider_rows(result, str, name))
            )
        if name == "auth_fn" and not isinstance(result, (bool, str)):
            raise TypeError("Provider auth_fn must return text, a boolean or None")
        return result

    return invoke


@dataclass(frozen=True, slots=True)
class _Provider:
    """Pure provider declaration. `Extension.provider` adapts its callbacks to the host.

    Credential reads are passive, and only auth_fn may start a login. Callbacks are
    synchronous and may run without a session. Refresh accepts zero arguments or one
    rejected token (None if unknown), chosen without retrying callback errors.
    Enrichment and selection inputs remain JSON mappings owned by the router or config,
    not a second SDK schema for those domains. Callback outputs use typed records.
    """

    id: str
    label: str
    preset: ProviderPreset | None = None
    is_managed: bool = False
    get_token_fn: Callable[[], ProviderCredential | None] | None = None
    detect_fn: Callable[[], ProviderCredential | None] | None = None
    status_fn: Callable[[], ProviderStatus | None] | None = None
    logout_fn: Callable[[], None] | None = None
    limits_fn: Callable[[], ProviderLimits | None] | None = None
    refresh_token_fn: (
        Callable[[str | None], ProviderCredential | None]
        | Callable[[], ProviderCredential | None]
        | None
    ) = None
    auth_fn: Callable[[Callable[[str], None]], str | bool | None] | None = None
    auth_prompt_fn: Callable[[], Sequence[str] | str | None] | None = None
    enrich_models_fn: (
        Callable[
            [Mapping[str, JSONInput], Mapping[str, JSONInput]],
            Sequence[ProviderModel] | None,
        ]
        | None
    ) = None
    on_selected_fn: Callable[[Mapping[str, JSONInput]], None] | None = None

    def __post_init__(self) -> None:
        _provider_text(self.id, "provider id", required=True)
        _provider_text(self.label, "provider label", required=True)
        _provider_bool(self.is_managed, "is_managed")
        if self.preset is not None and not isinstance(self.preset, ProviderPreset):
            raise TypeError("Provider preset must be a ProviderPreset")
        for name, fn in self._callbacks().items():
            _provider_callback(name, fn)

    def _callbacks(self) -> dict[str, Callable[..., object] | None]:
        return {
            "get_token_fn": self.get_token_fn,
            "detect_fn": self.detect_fn,
            "status_fn": self.status_fn,
            "logout_fn": self.logout_fn,
            "limits_fn": self.limits_fn,
            "refresh_token_fn": self.refresh_token_fn,
            "auth_fn": self.auth_fn,
            "auth_prompt_fn": self.auth_prompt_fn,
            "enrich_models_fn": self.enrich_models_fn,
            "on_selected_fn": self.on_selected_fn,
        }

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "provider",
            "id": self.id,
            "label": self.label,
            "preset": _provider_wire(self.preset),
            "is_managed": self.is_managed,
            **{
                name: _provider_callback(name, fn)
                for name, fn in self._callbacks().items()
            },
        }
