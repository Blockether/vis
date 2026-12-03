"""Check the Python file shim against the shared file verb fixture."""

import base64
import json
from pathlib import Path
from runpy import run_path

import pytest

ROOT = Path(__file__).resolve().parents[3]
TABLE = json.loads(
    (
        ROOT / "packages/vis-contract/resources/vis-contract/fixtures/file-verbs.json"
    ).read_text(encoding="utf-8")
)


def _put_file(path, source):
    if source.get("state") == "directory":
        path.mkdir()
    elif "base64" in source:
        path.write_bytes(base64.b64decode(source["base64"]))
    elif "text" in source:
        path.write_bytes(source["text"].encode("utf-8"))


def _get_file(path, source):
    if not path.exists():
        return {"state": "missing"}
    if path.is_dir():
        return {"state": "directory"}
    data = path.read_bytes()
    if "base64" in source:
        return {"base64": base64.b64encode(data).decode("ascii")}
    return {"text": data.decode("utf-8")}


def _run(case, root):
    relative = TABLE["path"]
    path = root / relative
    source = case["file"]
    _put_file(path, source)
    # The shim supplies the file page methods. Only the result bases come from the runtime.
    shim = run_path(
        str(ROOT / "resources/vis-host-python/file.py"),
        init_globals={
            "project_root_path": root,
            "__VisGrep__": str,
            "__VisResultStr__": str,
        },
    )
    call = case["call"].copy()
    verb = call.pop("tool")
    try:
        result = shim[verb](relative, **call)
    except (OSError, ValueError, TypeError) as error:
        observed = {"message": str(error).replace(str(root), "<root>")}
    else:
        if verb == "show":
            text = str(result)
            observed = {"text": text, "next_offset": result.next_offset, "footer": None}
            if result.next_offset is not None:
                prefix = text + "\n"
                capped = str(result.all(max_pages=1))
                assert capped.startswith(prefix)
                observed["footer"] = capped.removeprefix(prefix)
        else:
            observed = {"preview": str(result)}
    after = _get_file(path, source)
    if verb == "edit":
        observed["file"] = after
    else:
        assert after == source
    return observed


@pytest.mark.parametrize("case", TABLE["cases"], ids=lambda case: case["name"])
def test_file_verbs(case, tmp_path):
    assert _run(case, tmp_path) == case["expect"]
