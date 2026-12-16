"""Read and change the Vis web brand."""

from __future__ import annotations

from collections.abc import Sequence
from typing import TYPE_CHECKING

from blockether.vis._ops import operation

if TYPE_CHECKING:
    from blockether.vis.types import WebBrand, WebBrandHref, WebBrandLink, WebBrandTheme

__all__ = ["get", "set", "clear"]


@operation("brand.get")
def get() -> WebBrand:
    """Read the configured brand."""
    ...


@operation("brand.set")
def set(
    *,
    name: str | None = None,
    logo: str | None = None,
    href: WebBrandHref | None = None,
    links: Sequence[WebBrandLink] | None = None,
    theme: WebBrandTheme | None = None,
) -> WebBrand:
    """Set the configured brand."""
    ...


@operation("brand.clear")
def clear() -> None:
    """Clear the custom brand."""
    ...
