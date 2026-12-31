"""Give every test a clean host and use the built distribution."""

import pytest


@pytest.fixture(autouse=True)
def outside_home(monkeypatch, tmp_path_factory):
    """Keep the state and the shell logs of the host out of the real `~/.vis`."""
    monkeypatch.setenv("VIS_OUTSIDE_HOME", str(tmp_path_factory.mktemp("outside")))
