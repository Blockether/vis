"""Check the Python extension API and worker fixtures against the host contract."""

import json
from importlib.resources import files
from pathlib import Path

import blockether.vis as vis
import pytest
from blockether.vis import _contracts, _ops


def test_python_operations_in_the_extension_host_contract():
    services = _contracts.schema("extension-host")["x-vis-services"]
    operation_table = _contracts.schema("sdk")["x-vis-sdk"]
    catalog = {row["id"] for row in operation_table["operations"]}
    denied = set(operation_table["host_denied"])
    supported_services = json.loads(
        files(vis).joinpath("_extension_services.json").read_text(encoding="utf-8")
    )
    assert supported_services
    assert supported_services.keys() <= services.keys()
    for service_id, supported in supported_services.items():
        assert supported.keys() <= {"operations", "doors", "declaration"}, service_id
        assert supported, service_id
        for op in supported.get("operations", []):
            assert op in catalog - denied, op
            namespace, dot, member = op.partition(".")
            export = getattr(vis, namespace, None)
            if dot:
                export = getattr(export, member, None)
            elif isinstance(export, type):
                export = export.__init__
            assert _ops.require_operation(export).id == op
        if declaration := supported.get("declaration"):
            assert services[service_id]["phase"] == "bind", service_id
            owner, member = declaration.split(".")
            assert callable(getattr(getattr(vis, owner), member))


def test_extension_worker_frame_fixture():
    fixtures = (
        Path(__file__).resolve().parents[2]
        / "vis-contract/resources/vis-contract/fixtures/extension-host.json"
    )
    examples = json.loads(fixtures.read_text(encoding="utf-8"))
    for example in examples["valid_frames"]:
        value = example["value"]
        assert _contracts.validate("extension-host", example["definition"], value) == value
    for example in examples["invalid_frames"]:
        with pytest.raises(ValueError):
            _contracts.validate("extension-host", example["definition"], example["value"])
