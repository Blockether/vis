"""Models that providers make available to Vis."""

from __future__ import annotations

import builtins
from typing import TYPE_CHECKING, Self, TypeAlias

from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._wire import _LazyModule

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._binding import Binding
    from blockether.vis._types_generated import ModelsCatalog, ProviderModel
else:
    _types = _LazyModule("blockether.vis._types_generated")


def _models(raw: ModelsCatalog | list[ProviderModel], maker: Maker) -> list[Model]:
    return maker.many(Model, raw["models"] if isinstance(raw, dict) else raw)


_Record: TypeAlias = "ProviderModel"


class Model(Entity[_Record]):
    """One model and its capabilities, pricing, and limits."""

    provider: str = field("provider", "The provider of this model.")
    name: str = field("name", "The name of this model.")
    label: str = field("label", "The label of this model.")
    is_available: bool = field("is_available", "Whether this model is available.")
    pricing: _types.ProviderPricing | None = field(
        "pricing", "The rates for this model.", None
    )
    billing: _types.ProviderBilling = field(
        "billing", "The billing method of this model."
    )
    provider_limits: _types.ProviderReport = field(
        "limits", "The limits report of this provider."
    )
    is_reasoning_supported: bool = field(
        "is_reasoning_supported", "Whether this model supports reasoning."
    )
    is_tools_supported: bool = field(
        "is_tools_supported", "Whether this model can call tools."
    )
    is_vision_supported: bool = field(
        "is_vision_supported", "Whether this model accepts images."
    )
    is_default: bool = field("is_default", "Whether this is the default model.")
    modalities: _types.ProviderModelModalities = field(
        "modalities", "The input and output types of this model."
    )
    pricing_source: str | None = field(
        "pricing_source", "The source of the pricing data.", None
    )
    family: str | None = field("family", "The family of this model.", None)
    context: int | None = field("context", "The context size in tokens.", None)
    input_limit: int | None = field("input_limit", "The input limit in tokens.", None)
    output_limit: int | None = field(
        "output_limit", "The output limit in tokens.", None
    )
    knowledge_cutoff: str | None = field(
        "knowledge_cutoff", "The date of the knowledge cutoff.", None
    )
    release_date: str | None = field(
        "release_date", "The date when the provider released this model.", None
    )

    @property
    def reasoning_options(self) -> tuple[str, ...]:
        """Return the reasoning options of this model."""
        return tuple(self._data["reasoning_options"])

    @classmethod
    def _from_wire(cls, data: object, binding: Binding) -> Self:
        if isinstance(data, dict):
            data = {"id": f"{data['provider']}/{data['name']}", **data}
        return super()._from_wire(data, binding)

    @classmethod
    @operation("Model.list", kind="classmethod", result=_models)
    def list(
        cls,
        *,
        provider: str | None = None,
        is_available: bool | None = None,
        timeout: float | None = None,
    ) -> builtins.list[Model]:
        """List the models that match the provider and availability."""
        ...

    @classmethod
    @operation("Model.limits", kind="classmethod")
    def limits(cls, provider: str) -> _types.ProviderReport:
        """Read the limits of this provider."""
        ...
