"""Issue #253: the staged declarations share a loader, never an implicit host.

Run in a trusted runtime worker, not the SDK wheel.
"""

import importlib
import sys
from contextlib import contextmanager
from pathlib import Path
from types import ModuleType, SimpleNamespace
from unittest.mock import patch

import vis_sdk


@contextmanager
def raises(message):
    try:
        yield
    except RuntimeError as error:
        assert message in str(error), str(error)
    else:
        raise AssertionError("Expected RuntimeError: " + message)


def test_staged_sdk_precedes_installed_copy(sdk_root, payload_root=None):
    sys.path.insert(0, sdk_root)
    namespace = importlib.import_module("blockether")
    installed_paths = list(namespace.__path__)
    sibling = ModuleType("blockether.sibling")
    sys.modules[sibling.__name__] = sibling

    package = vis_sdk.load()
    sdk = vis_sdk.load()

    root = Path(payload_root) if payload_root else Path(vis_sdk.__file__).parent / "vis_engine"
    staged = root / "blockether"
    assert (staged / "vis/_data/schema/gateway.json").is_file()
    assert Path(package.__file__).parent == staged / "vis"
    assert Path(sdk.__file__).parent == staged / "vis"
    assert sys.modules["blockether"] is namespace
    assert namespace.__path__ == [str(staged), *(p for p in installed_paths if p != str(staged))]
    assert sys.modules[sibling.__name__] is sibling
    assert "blockether.vis._outside" not in sys.modules
    assert sdk.activity.ActivityProgress("Inspect SDK", value=1, total=2).to_wire() == {
        "type": "progress",
        "label": "Inspect SDK",
        "value": 1,
        "total": 2,
    }


def test_explicit_extension_host_is_not_reused_by_sandbox():
    sdk = vis_sdk.load()
    from blockether.vis._binding import Binding, bind

    class Backend:
        def call(self, op, args, binding):
            assert op == "state.get"
            assert binding.owner == "trusted"
            return "trusted " + args["key"]

    binding = Binding(Backend(), "host", owner="trusted")
    with bind(binding):
        assert sdk.state.get("key") == "trusted key"
    with raises("no Vis binding"):
        sdk.state.get("key")
    assert "blockether.vis._outside" not in sys.modules
    with bind(binding):
        assert sdk.state.get("key") == "trusted key"


def test_bindings_share_one_sdk_module():
    package = vis_sdk.load()
    from blockether.vis._binding import Binding, bind

    for name in ("first", "second"):
        with bind(Binding(SimpleNamespace(), "host", owner=name)):
            assert vis_sdk.load() is package
            assert importlib.import_module("blockether.vis") is package
    assert vis_sdk.load() is package


def _broken_loader(loader, module):
    raise RuntimeError("broken source")


def test_sdk_loader_does_not_reload_the_shared_module():
    sdk = vis_sdk.load()
    with patch.object(importlib.machinery.SourceFileLoader, "exec_module", _broken_loader):
        assert vis_sdk.load() is sdk
    assert sys.modules["blockether.vis"] is sdk


def test_failed_first_load_leaves_no_partial_module():
    vis_sdk.load()
    parent = sys.modules["blockether"]
    with patch.dict(sys.modules):
        sys.modules.pop("blockether.vis")
        with patch.object(importlib.machinery.SourceFileLoader, "exec_module", _broken_loader):
            with raises("broken source"):
                vis_sdk.load()
        assert "blockether.vis" not in sys.modules
    assert vis_sdk.load() is parent.vis
