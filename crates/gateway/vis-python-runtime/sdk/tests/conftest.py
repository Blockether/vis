"""Give every test a clean host and use the built distribution."""

import pytest


@pytest.fixture(autouse=True)
def counted_downloads(monkeypatch):
    """Installs record download reports here instead of reaching the live catalog."""
    from blockether.vis import extension_package

    counted = []
    monkeypatch.setattr(
        extension_package, "_count_download", lambda *source: counted.append(source)
    )
    return counted


@pytest.fixture(autouse=True)
def outside_home(monkeypatch, tmp_path_factory):
    """Keep the state and the shell logs of the host out of the real `~/.vis`."""
    monkeypatch.setenv("VIS_OUTSIDE_HOME", str(tmp_path_factory.mktemp("outside")))
