"""Keep the generated extension reference's examples executable and host-free."""

import inspect
import re
import socket
import subprocess
import sys
from pathlib import Path
from types import ModuleType

import pytest
from blockether.vis import activity, extension_package


def test_reference_examples_execute_without_host_or_network(monkeypatch, tmp_path):
    manual = Path(__file__).resolve().parents[3] / "resources/vis-docs"
    source = (manual / "extension-design.md").read_text(encoding="utf-8")
    (example,) = re.findall(r"```python\n# counter.py\n(.*?)\n```", source, re.S)

    def refuse(*args, **kwargs):
        pytest.fail(
            "This reference example must not start a process or use the network"
        )

    monkeypatch.setattr(subprocess, "Popen", refuse)
    monkeypatch.setattr(socket, "create_connection", refuse)
    module = ModuleType("reference_counter")
    monkeypatch.setitem(sys.modules, module.__name__, module)
    exec(compile(example, "counter.py", "exec", dont_inherit=True), module.__dict__)
    path = tmp_path / "count"
    assert module.Counter().read(str(path)).value == 0
    assert module.Counter().write(str(path), value=8).value == 8
    assert module.Counter().read(str(path)).value == 8
    assert module.catalog.spec("counter.write").tag == "mutation"


@pytest.mark.parametrize("module", [activity, extension_package])
def test_module_introductions_link_to_pages_of_the_manual(module):
    source = inspect.getdoc(module)
    manual = Path(__file__).resolve().parents[3] / "resources/vis-docs"
    links = re.findall(r"https://vis\.blockether\.com/([a-z-]+)\.html", source)
    assert links
    for page in links:
        assert (manual / f"{page}.md").is_file(), page
