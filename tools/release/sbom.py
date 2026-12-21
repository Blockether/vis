"""Offline CycloneDX inventory of staged files and conservative build inputs.

Run from a matching source checkout with Python 3.11+:
  python3 tools/release/sbom.py --native extracted/vis --web apps/vis-companion/dist > bom.json
Repeat with --check bom.json to detect drift. Keep the baseline outside both trees.
Locked inputs include build, optional and test dependencies. They are not a claim
that every package ships. Local crates have no archive checksum in Cargo.lock.
This does not build, sign or attest the origin of either input tree.
"""

import argparse
import base64
import hashlib
import json
import re
import sys
import tomllib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def component(ref, name, version, kind="library", **attributes):
    if not all(isinstance(s, str) and s.strip() for s in (name, version)):
        raise ValueError(f"Missing name or version: {ref}")
    item = {"type": kind, "bom-ref": ref, "name": name, "version": version}
    if attributes:
        item["properties"] = [
            {"name": f"vis:{key}", "value": value} for key, value in attributes.items()
        ]
    return item


def hashed(item, value, bits=256):
    if not re.fullmatch(rf"[0-9a-f]{{{bits // 4}}}", value):
        raise ValueError(f"Invalid digest: {item['bom-ref']}")
    item["hashes"] = [{"alg": f"SHA-{bits}", "content": value}]
    return item


def commit_id(revision):
    if not re.fullmatch(r"[0-9a-f]{40}", revision):
        raise ValueError("Expected a full Git revision")
    return revision


def cargo(lock):
    for package in lock["package"]:
        name, version = package["name"], package["version"]
        source = package.get("source", "workspace")
        ref = f"cargo:{name}@{version}:{source}"
        item = component(ref, name, version, source=source)
        if source.startswith("registry+"):
            hashed(item, package["checksum"])
        elif source.startswith("git+"):
            commit_id(source.rsplit("#", 1)[-1])
        elif source != "workspace":
            raise ValueError(f"Unknown Cargo source: {name}")
        yield item


def npm(app, lock):
    packages = lock["packages"]
    if lock["lockfileVersion"] != 3 or packages[""]["name"] != app:
        raise ValueError(f"Unexpected npm lock: {app}")
    for path, package in packages.items():
        if not path:
            continue
        ref = f"npm:{app}:{path}"
        name = package.get("name", path.rsplit("node_modules/", 1)[-1])
        if package.get("inBundle") is True:
            parent = path.rpartition("/node_modules/")[0]
            if not parent or parent not in packages:
                raise ValueError(f"No containing package: {ref}")
            yield component(
                ref, name, package["version"], bundled_in=f"npm:{app}:{parent}"
            )
            continue
        alg, encoded = package["integrity"].split("-", 1)
        if alg != "sha512":
            raise ValueError(f"Unexpected npm integrity: {ref}")
        yield hashed(
            component(ref, name, package["version"]),
            base64.b64decode(encoded, validate=True).hex(),
            512,
        )


def runtime_pins(lock):
    pins = {}
    for line in lock.read_text(encoding="utf-8").splitlines():
        parts = line.partition("#")[0].split()
        if not parts:
            continue
        url, revision = parts
        if url in pins:
            raise ValueError(f"Duplicate runtime source: {url}")
        pins[url] = commit_id(revision)
    return pins


def inputs(root):
    engine = root / "contract/engine"
    locks = [
        root / "Cargo.lock",
        engine / "runtimes.lock",
        engine / "resources/vis-jail/release.json",
    ]
    yield from cargo(tomllib.loads(locks[0].read_text(encoding="utf-8")))
    for url, revision in runtime_pins(locks[1]).items():
        yield component(f"runtime:{url}", url.rsplit("/", 1)[-1], revision, source=url)
    jail = json.loads(locks[2].read_bytes())
    for target, checksum in jail["sha256"].items():
        yield hashed(
            component(f"jail:{target}", "vis-jail", jail["tag"], target=target),
            checksum,
        )
    for app in ("vis-companion", "vis-docs"):
        lock = root / "apps" / app / "package-lock.json"
        locks.append(lock)
        yield from npm(app, json.loads(lock.read_bytes()))
    for lock in locks:
        name = lock.relative_to(root).as_posix()
        checksum = digest(lock)
        yield hashed(component(f"input:{name}", name, checksum, "file"), checksum)


def files(root):
    if root.is_symlink() or not root.is_dir():
        raise ValueError(f"Expected a regular directory: {root}")
    for path in root.iterdir():
        if path.is_symlink() or not (path.is_dir() or path.is_file()):
            raise ValueError(f"Expected a regular file or directory: {path}")
        if path.is_dir():
            yield from files(path)
        else:
            yield path


def package_versions(root, manifest, paths):
    """Use the staged descriptor version, not the enclosing Vis version."""
    engine = root / "contract/engine"
    pins = runtime_pins(engine / "runtimes.lock")
    packages = {}
    for entry in manifest.get("runtimes", []):
        name, version = entry["id"], entry["version"]
        source, revision = entry["repository"], entry["revision"]
        prefix = f"runtimes/{name}/{version}"
        if prefix in packages or len(prefix.split("/")) != 3:
            raise ValueError(f"Invalid runtime package: {prefix}")
        descriptor = json.loads(paths[f"{prefix}/vis-runtime.json"].read_bytes())
        if (descriptor["id"], descriptor["version"]) != (name, version):
            raise ValueError(f"Runtime descriptor mismatch: {prefix}")
        if re.fullmatch(r"crates/gateway/[a-z0-9-]+", source):
            # Workspace revisions are input tree digests, not external Git pins.
            if not re.fullmatch(r"[0-9a-f]{64}", revision):
                raise ValueError(f"Invalid workspace revision: {prefix}")
        elif pins.get(source) != commit_id(revision):
            raise ValueError(f"Runtime pin mismatch: {prefix}")
        packages[prefix] = (version, {"source": source, "revision": revision})

    jail = json.loads((engine / "resources/vis-jail/release.json").read_bytes())
    for target, checksum in jail["sha256"].items():
        prefix = f"vis-jail/prebuilds/{target}"
        metadata = paths.get(f"{prefix}/release.json")
        if metadata is None:
            continue
        installed = json.loads(metadata.read_bytes())
        if (installed["tag"], installed["commit"], installed["archiveSha256"]) != (
            jail["tag"],
            jail["commit"],
            checksum,
        ):
            raise ValueError(f"Jail pin mismatch: {target}")
        packages[prefix] = (jail["tag"], {"revision": jail["commit"]})
    return packages


def artifacts(root, native, web):
    native_files = {p.relative_to(native).as_posix(): p for p in files(native)}
    manifest = json.loads(native_files["manifest.json"].read_bytes())
    agent = (
        "vis-agent-native.exe"
        if "windows" in manifest["target"]
        else "vis-agent-native"
    )
    if agent not in native_files:
        raise ValueError("Missing native agent")
    packages = package_versions(root, manifest, native_files)
    actual = []
    for name, path in native_files.items():
        checksum = digest(path)
        if name != "manifest.json":
            actual.append(
                {"file": name, "bytes": path.stat().st_size, "sha256": checksum}
            )
        version, metadata = manifest["version"], {}
        if name.startswith(("runtimes/", "vis-jail/prebuilds/")):
            version, metadata = packages["/".join(name.split("/", 3)[:3])]
        yield hashed(
            component(
                f"native:{name}",
                name,
                version,
                "file",
                target=manifest["target"],
                commit=commit_id(manifest["commit"]),
                **metadata,
            ),
            checksum,
        )
    if sorted(actual, key=lambda x: x["file"]) != sorted(
        manifest["files"], key=lambda x: x["file"]
    ):
        raise ValueError("Native bundle differs from its manifest")
    version = json.loads((root / "apps/vis-companion/package-lock.json").read_bytes())[
        "version"
    ]
    for path in files(web):
        name = path.relative_to(web).as_posix()
        yield hashed(component(f"web:{name}", name, version, "file"), digest(path))


def inventory(root, native, web):
    items = [*inputs(root), *artifacts(root, native, web)]
    refs = {item["bom-ref"] for item in items}
    if len(refs) != len(items) or "web:index.html" not in refs:
        raise ValueError("Duplicate components or missing Companion index")
    bom = {
        "bomFormat": "CycloneDX",
        "specVersion": "1.6",
        "version": 1,
        "components": sorted(items, key=lambda item: item["bom-ref"]),
    }
    return (json.dumps(bom, sort_keys=True, indent=2) + "\n").encode()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--native", type=Path, required=True)
    parser.add_argument("--web", type=Path, required=True)
    parser.add_argument("--check", type=Path)
    args = parser.parse_args()
    try:
        output = inventory(ROOT, args.native, args.web)
        if args.check:
            if args.check.read_bytes() != output:
                raise ValueError("SBOM drift: locked inputs or staged files changed")
        else:
            sys.stdout.buffer.write(output)
    except (ValueError, KeyError, TypeError, OSError) as exc:
        sys.exit(f"SBOM: {exc}")


if __name__ == "__main__":
    main()
