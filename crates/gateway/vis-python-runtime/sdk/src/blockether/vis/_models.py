"""The model catalog that the gateway pickers show, with price, billing and limits."""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from typing import TYPE_CHECKING

from blockether.vis._contracts import validate
from blockether.vis._wire import JSONValue, _LazyModule, build

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
else:
    _types = _LazyModule("blockether.vis._types_generated")


@dataclass(frozen=True, slots=True)
class Model:
    """One model with its price, billing, capabilities and provider limits.

    ``pricing`` gives USD rates for 1M tokens: ``input``, ``output`` and the optional
    ``cache_read`` and ``cache_write``. Each item in ``pricing["tiers"]`` applies when
    a request uses more than ``above_tokens`` input tokens. Turn costs use the same
    rates. ``pricing`` is None when no price is known.

    ``billing`` is ``metered`` for an API key, ``subscription`` for an account
    sign-in and ``local`` for a provider without credentials. ``limits`` is the
    limits report of the provider; all models of one provider share it.
    """

    provider: str
    name: str
    label: str
    pricing: _types.ProviderPricing | None
    billing: _types.ProviderBilling
    is_reasoning_supported: bool
    reasoning_options: tuple[str, ...]
    is_tools_supported: bool
    is_vision_supported: bool
    modalities: _types.ProviderModelModalities
    is_available: bool
    is_default: bool
    limits: _types.ProviderReport
    pricing_source: str | None = None
    family: str | None = None
    context: int | None = None
    input_limit: int | None = None
    output_limit: int | None = None
    knowledge_cutoff: str | None = None
    release_date: str | None = None

    @classmethod
    def from_wire(cls, value: _types.ProviderModel | Mapping[str, JSONValue]) -> Model:
        """Make a model from its wire form. Raise ValueError when the data does not match the contract schema."""
        row = validate("provider", "model", value)
        options = tuple(row["reasoning_options"])
        known = {**row, "reasoning_options": options}
        return build(cls, cls.__dataclass_fields__, known)

    @classmethod
    def many(
        cls, value: Sequence[_types.ProviderModel | Mapping[str, JSONValue]]
    ) -> tuple[Model, ...]:
        """Make a tuple of models from a wire list. Raise ValueError when the data does not match the contract schema."""
        validate("provider", "models", value)
        return tuple(cls.from_wire(row) for row in value)


def _pair(value: object, name: str) -> tuple[str | None, str | None]:
    if value is None:
        return None, None
    if not isinstance(value, dict):
        raise ValueError(f"{name} must be an object or null")
    provider, model = value.get("provider"), value.get("model")
    if not all(item is None or isinstance(item, str) for item in (provider, model)):
        raise ValueError(f"{name} provider and model must be strings")
    return provider, model


@dataclass(frozen=True, slots=True)
class SessionModel:
    """The model of the next turn of a session.

    ``provider`` and ``model`` are the pin when ``is_pinned`` is true, else the
    default pair. ``default_provider`` and ``default_model`` are the pair that the
    turns use without a pin; a project configuration can change it.
    """

    provider: str | None
    model: str | None
    is_pinned: bool
    default_provider: str | None = None
    default_model: str | None = None

    @classmethod
    def from_wire(cls, value: object) -> SessionModel:
        """Read the model and the default of a session from a response.

        Raise ValueError when the response is not a dict, an entry is not a dict
        or None, or an entry has a `provider` or `model` field that is not a
        string or None.
        """
        if not isinstance(value, dict):
            raise ValueError("session model must be an object")
        pinned = _pair(value.get("model"), "model")
        default = _pair(value.get("default"), "default")
        is_pinned = pinned[1] is not None
        provider, model = pinned if is_pinned else default
        return cls(provider, model, is_pinned, *default)
