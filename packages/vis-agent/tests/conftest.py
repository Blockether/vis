"""Make the package importable from the checkout, and give every test a clean host."""

import os
import sys
from pathlib import Path

if not os.environ.get("VIS_TEST_INSTALLED"):
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "src"))

import pytest  # noqa: E402


@pytest.fixture(autouse=True)
def counted_downloads(monkeypatch):
    """Installs record download reports here instead of reaching the live catalog."""
    from blockether.vis import extension_package

    counted = []
    monkeypatch.setattr(
        extension_package, "_count_download", lambda *source: counted.append(source)
    )
    return counted
