"""Stage the descriptor and the Python sources in a new package directory."""

import argparse
import json
import shutil
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def copy(source, target):
    target.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(source, target)


def write_manifest(target, manifest):
    manifest["version"] = (ROOT / "VIS_PYTHON_VERSION").read_text().strip()
    (target / "vis-runtime.json").write_text(
        json.dumps(manifest, ensure_ascii=False) + "\n", encoding="utf-8"
    )


def stage_extension(target):
    for source in sorted((ROOT / "package/session").glob("*.py")):
        copy(source, target / source.name)

    for name in ("tls_policy.py", "vis_bytecode.py", "vis_pipes.py"):
        copy(ROOT / "resources/vis-python" / name, target / "vis-python" / name)

    stage_sdk(target)


def stage_sdk(target):
    sdk = ROOT / "sdk/src/blockether/vis"
    files = {
        Path("sdk/blockether/vis") / source.relative_to(sdk): source
        for source in sdk.rglob("*")
        if source.is_file()
        and (
            source.suffix == ".py"
            or source.name in {"_builders.json", "_extension_services.json"}
        )
    }
    schemas = ROOT.parents[2] / "contract/schema"
    if not (schemas / "gateway.json").is_file():
        raise FileNotFoundError(schemas / "gateway.json")
    files.update(
        {
            Path("sdk/blockether/vis/_data/schema")
            / source.relative_to(schemas): source
            for source in schemas.rglob("*.json")
        }
    )
    if (target / "sdk").exists():
        shutil.rmtree(target / "sdk")
    for name in sorted(files):
        copy(files[name], target / name)
    (target / "sdk-files.txt").write_text(
        "".join(name.as_posix() + "\n" for name in sorted(files)), encoding="utf-8"
    )


def stage(target):
    target.mkdir(parents=True, exist_ok=True)
    source = ROOT / "package/session/vis-runtime.json"
    copy(source.with_name("vis-tests.json"), target / "vis-tests.json")
    write_manifest(target, json.loads(source.read_text(encoding="utf-8")))
    stage_extension(target / "extension")
    resources = ROOT / "resources/vis-python"
    for name in (
        "session_peer",
        "session_eval",
        "session_bindings",
        "session_source",
        "session_state",
        "session_platform",
        "session_policy",
        "session_processes",
        "session_contract",
        "session_display",
        "session_history",
        "vis_bytecode",
        "vis_pipes",
    ):
        copy(resources / f"{name}.py", target / "vis-python" / f"{name}.py")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("target", type=Path)
    stage(parser.parse_args().target)
