"""Compare shipped extension protocol calls with the native host table."""

import argparse
import ast
import json
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / "tests/sdk/extension-services.json"


def descriptor(packages, name):
    paths = sorted((packages / name).glob("*/vis-runtime.json"))
    if len(paths) != 1:
        raise ValueError(f"Stage one {name} package, found {len(paths)}")
    return paths[0].parent, json.loads(paths[0].read_text())


def entry(root, desc, script):
    for arg in desc["commands"]["extension"]:
        if arg == "${runtime_dir}/" + script:
            return root / script
    raise ValueError(f"Review the new {desc['id']} extension entry point")


def python_services(peer):
    sdk = peer.parent / "sdk/blockether/vis"
    backend = sdk / "_backend"
    catalog = json.loads((sdk / "_extension_services.json").read_text())
    calls = set()
    sources = (
        (peer, {"host_call": 1}),
        (peer.with_name("vis_extension_access.py"), {"exchange": 1}),
        (backend / "_extension_services.py", {"_invoke": 0}),
        (backend / "_package_views.py", {"_invoke": 0}),
        (backend / "_extension_waits.py", {"invoke": 0}),
        (backend / "_package_streams.py", {"invoke": 0}),
    )
    for path, callees in sources:
        tree = ast.parse(path.read_text(), filename=str(path))
        bindings = {
            node.targets[0].id: node.value for node in ast.walk(tree)
            if isinstance(node, ast.Assign) and len(node.targets) == 1
            and isinstance(node.targets[0], ast.Name)
            and node.targets[0].id in ("_CONTEXT", "service")
        }
        for node in ast.walk(tree):
            if not isinstance(node, ast.Call):
                continue
            name = getattr(node.func, "attr", getattr(node.func, "id", None))
            if name not in callees:
                continue
            service = node.args[callees[name]]
            if isinstance(service, ast.Name) and service.id == "service":
                if path.name == "_extension_services.py" and name == "_invoke":
                    # Forward the bus operation from _package_streams.py.
                    continue
                if "service" in bindings:
                    service = bindings["service"]
            if isinstance(service, ast.Constant) and isinstance(service.value, str):
                calls.add(service.value)
            elif (isinstance(service, ast.Subscript)
                  and isinstance(service.value, ast.Name) and service.value.id == "_CONTEXT"):
                calls.update(ast.literal_eval(bindings["_CONTEXT"]).values())
            elif ast.unparse(service) == "op.replace('.', '-')":
                calls.update(name for name, row in catalog.items() if any(
                    op.startswith("state.") for op in row.get("operations", [])
                ))
            else:
                raise ValueError(f"Review dynamic service in {path.name}:{node.lineno}")
    return sorted(calls)


def babashka_services(root, worker):
    source = worker.read_text()
    if "[vis :as sdk]" in source:
        files = [root / "vis.clj", *sorted((root / "vis").rglob("*.clj"))]
        names = [name for path in files for name in re.findall(
            r"\(context/call!\s+([^\s)]+)", path.read_text(),
        )]
    elif "extension_sdk.bb" in source:
        names = re.findall(r"\(call!\s+([^\s)]+)", (root / "extension_sdk.bb").read_text())
    else:
        raise ValueError("Review the Babashka extension SDK file")
    if not names or any(not re.fullmatch(r":[a-z][a-z-]+", name) for name in names):
        raise ValueError("Review the Babashka service calls")
    return sorted({name[1:] for name in names})


def staged_services(packages):
    py, py_desc = descriptor(packages, "python")
    bb, bb_desc = descriptor(packages, "babashka")
    return {
        "python": python_services(entry(py, py_desc, "extension/vis_extension_peer.py")),
        "babashka": babashka_services(bb, entry(bb, bb_desc, "extension_worker.clj")),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    pin = next(row.split()[1] for row in (ROOT / "contract/engine/runtimes.lock").read_text().splitlines()
               if row.split() and row.split()[0].endswith("/vis-python-runtime"))
    parser.add_argument("--packages", type=Path,
                        default=ROOT / "target/sdk-suite" / pin / "packages/runtimes")
    parser.add_argument("--print", action="store_true", help="Print the staged service names.")
    args = parser.parse_args()
    actual = staged_services(args.packages)
    if args.print:
        print(json.dumps(actual, indent=2))
        return 0
    inventory = json.loads(FIXTURE.read_text())
    expected = {name: row["emitted"] for name, row in inventory.items()}
    for name in actual:
        for direction, left, right in (("added", actual, expected), ("removed", expected, actual)):
            for call in sorted(set(left[name]) - set(right[name])):
                print(f"{name} {direction}: {call}", file=sys.stderr)
    if actual != expected:
        return 1
    print(f"Staged extension service names: {len(actual['python'])} Python, "
          f"{len(actual['babashka'])} Babashka.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
