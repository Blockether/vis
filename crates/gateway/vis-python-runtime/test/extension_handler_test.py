"""Prove async tool binding against the staged extension worker."""

import os
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[1]


@pytest.fixture(scope="module")
def worker(tmp_path_factory):
    if package := os.environ.get("VIS_PYTHON_SESSION_PACKAGE"):
        return Path(package).resolve() / "extension"
    package = tmp_path_factory.mktemp("extension-worker")
    subprocess.run(
        [sys.executable, str(ROOT / "scripts/stage-session-data.py"), str(package)],
        check=True,
    )
    return package / "extension"


@pytest.mark.parametrize("origin", ["plain", "package", "discovered"])
@pytest.mark.parametrize("async_tool", [True, False])
def test_tool_binding(worker, tmp_path, origin, async_tool):
    entry = tmp_path / "entry.py"
    header = ""
    if origin != "plain":
        header = (
            "from blockether.vis import Extension\n"
            + (
                "ext = Extension()\n"
                if origin == "package"
                else "ext = Extension('greeter', description='A test extension.')\n"
            )
            + "@ext.tool\n"
        )
    entry.write_text(
        header
        + ("async " if async_tool else "")
        + 'def greet(name: str) -> str:\n    """Return a greeting."""\n'
        + "    return 'Hi ' + name\n",
        encoding="utf-8",
    )
    subprocess.run(
        [
            sys.executable,
            "-I",
            "-B",
            "-c",
            PROBE,
            str(worker),
            str(tmp_path),
            origin,
            str(async_tool),
        ],
        check=True,
    )


PROBE = """
import sys

sys.path.insert(0, sys.argv[1])
from vis_extension_peer import Extension, Fault

root, origin, is_async = sys.argv[2:]
ext = Extension()
declaration = {
    "name": "greeter",
    "description": "A test extension.",
    "implementations": {"python": "entry.py"},
    "tools": [{
        "id": "greet", "doc": "Return a greeting.",
        "parameters": [{"name": "name", "type": "string", "required": True}],
        "result": {"type": "string"},
    }],
}
request = {"package_dir": root, "implementation": "entry.py", "prepared": {}}
if origin == "package":
    declaration["contract_version"] = 2
elif origin == "discovered":
    ext.ready = True
    declaration = ext.dispatch(
        {"op": "discover", "package_dir": root, "entry": "entry.py"}, None
    )["declaration"]
    request["origin"] = "discovered"
request["declaration"] = declaration
if is_async == "True":
    assert ext.bind(request) == {"bound": ["greet"]}
    assert ext.call({"target": "greet", "kind": "tool", "arguments": {"name": "Ada"}}, None) == "Hi Ada"
else:
    try:
        ext.bind(request)
    except Fault as error:
        assert error.code == "invalid-tool"
        assert str(error) == "Define tool 'greet' with async def."
    else:
        raise AssertionError("Bound a sync tool")
"""


def test_package_environment_is_local_to_each_context(worker):
    subprocess.run(
        [sys.executable, "-I", "-B", "-c", ENV_PROBE, str(worker)], check=True
    )


ENV_PROBE = """
import os
import sys
from contextvars import Context

sys.path.insert(0, sys.argv[1])
from vis_extension_peer import PackageEnvironment, _package_environment

key = "VIS_TEST_PACKAGE_OVERLAY"
os.environ[key] = "host"
env = PackageEnvironment()
first, second = Context(), Context()
first.run(_package_environment.set, {key: "first"})
second.run(_package_environment.set, {key: "second"})
first.run(env.__setitem__, key, "changed")
assert first.run(env.get, key) == "changed"
first.run(env.__delitem__, key)
assert first.run(env.get, key) is None
assert second.run(env.get, key) == "second"
assert env[key] == os.environ[key] == "host"
"""
