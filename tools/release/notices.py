"""Check staged distributions offline from the matching source checkout.

python3 tools/release/notices.py --native extracted/vis --web dist --bom bom.json --review review.json

Keep the trusted review outside both trees. Its inventory is the SHA-256 of
LIC-09's exact BOM. obligations lists additional reviewed component names,
artifact and notice file bom-refs and the expected sha256 of each notice.
Every file not covered by built-in rules or an obligation needs a reason
in the exemptions map (file bom-ref to review rationale).
Every runtime package needs a LICENSE. A workspace runtime ships the one from its
source. Any other text than the shared license needs an obligation, not an exemption.
The reviewer must identify bundled dependencies; lock entries alone do not
prove inclusion. This check neither approves licenses nor authenticates reviews.
"""

import argparse
import hashlib
import json
import runpy
import tomllib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TEXT = "THIRD_PARTY_NOTICES.txt"
SHARED_LICENSE = ROOT / "crates/gateway/vis-python-runtime/LICENSE"
INFERENCE = ROOT / "crates/gateway/vis-inference-c"
SOURCES = (
    INFERENCE / "NOTICE",
    INFERENCE / "LICENSE-tstt",
    INFERENCE / "c/d3-headers/LICENSE",
    INFERENCE / "zonos/LICENSE-zonos3",
    INFERENCE / "zonos/LICENSE-ggml",
    INFERENCE / "zonos/vendor/json-schema-validator/LICENSE",
    INFERENCE / "zonos/vendor/lmdb/COPYRIGHT",
    INFERENCE / "zonos/vendor/lmdb/LICENSE",
    ROOT / "crates/wire/vis-schema/NOTICE",
)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def distribution_license():
    text = (ROOT / "LICENSE").read_bytes()
    for package in tomllib.loads((ROOT / "Cargo.lock").read_text())["package"]:
        name = package["name"]
        if name == "symphonia" or name.startswith("symphonia-"):
            link = (
                f"https://crates.io/api/v1/crates/{name}/{package['version']}/download"
            )
            if link.encode() not in text.splitlines():
                raise ValueError(f"LICENSE lacks {link}")
    return text


def native_notices():
    return b"\n\n".join(
        f"--- {path.relative_to(ROOT).as_posix()} ---\n".encode() + path.read_bytes()
        for path in SOURCES
    )


def stage(native):
    (native / "LICENSE").write_bytes(distribution_license())
    (native / TEXT).write_bytes(native_notices())


def runtime_sources(components):
    """Map each staged runtime package to its source, whatever its name."""
    sources = {}
    for item in components:
        ref = item["bom-ref"]
        if ref.startswith("native:runtimes/"):
            properties = {row["name"]: row["value"] for row in item["properties"]}
            sources["/".join(ref.split("/", 3)[:3])] = properties["vis:source"]
    return sources


def required(files, web, runtimes):
    expected = {
        "native:LICENSE": distribution_license(),
        f"native:{TEXT}": native_notices(),
    }
    public = ROOT / "apps/vis-companion/public"
    for name in (TEXT, "justice-LICENSE.txt"):
        expected[f"web:{name}"] = (public / name).read_bytes()
    covered = {"native:manifest.json"}
    shared = SHARED_LICENSE.read_bytes()
    errors = []
    for package, source in runtimes.items():
        ref = f"{package}/LICENSE"
        if source.startswith("crates/"):
            expected[ref] = (ROOT / source / "LICENSE").read_bytes()
        elif files.get(ref) == digest(shared):
            covered.add(ref)
        elif files.get(ref) in (None, digest(b"")):
            errors.append(ref)
    for ref in files:
        if ref.startswith("native:vis-jail/prebuilds/"):
            expected["/".join(ref.split("/", 3)[:3]) + "/LICENSE"] = shared
        if ref.startswith("native:vis-docs/assets/fonts/") and ref.endswith(".woff2"):
            covered.add(ref)
            name = f"LICENSE-{Path(ref).stem}.txt"
            expected[f"native:vis-docs/assets/fonts/{name}"] = (
                ROOT / "resources/vis-docs/assets/fonts" / name
            ).read_bytes()
    errors += [
        ref
        for ref, data in expected.items()
        if not data.strip() or files.get(ref) != digest(data)
    ]
    export = "transcript-export.html"
    if f"web:{export}" in files:
        comment = b"<!--\n" + expected[f"web:{TEXT}"] + b"\n-->\n</head>"
        if comment not in (web / export).read_bytes():
            errors.append(f"web:{export}")
    if errors:
        raise ValueError("Missing or changed notices: " + ", ".join(errors))
    return covered | expected.keys()


def audit(native, web, bom, review):
    inventory = runpy.run_path(str(Path(__file__).with_name("sbom.py")))["inventory"]
    if inventory(ROOT, native, web) != bom:
        raise ValueError("Stale inventory")
    components = json.loads(bom)["components"]
    files = {
        item["bom-ref"]: item["hashes"][0]["content"]
        for item in components
        if item["bom-ref"].startswith(("native:", "web:"))
    }
    runtimes = runtime_sources(components)
    covered = required(files, web, runtimes)
    unpinned = {f"{package}/LICENSE" for package in runtimes} - covered
    if review["inventory"] != digest(bom):
        raise ValueError("Stale notice review")
    rows = review["obligations"]
    if not isinstance(rows, list) or not rows:
        raise ValueError("Missing review obligations")
    for row in rows:
        # A reviewed attribution can cover multiple files via separate rows.
        artifact, notice = row["artifact"], row["notice"]
        if (
            not isinstance(row["component"], str)
            or not row["component"].strip()
            or artifact not in files
            or notice not in files
            or artifact.partition(":")[0] != notice.partition(":")[0]
            or files[notice] != row["sha256"]
            or files[notice] == digest(b"")
        ):
            raise ValueError(
                f"Invalid obligation: {row['component']} ({artifact} -> {notice})"
            )
        covered.update((artifact, notice))
        unpinned.discard(notice)
    if unpinned:
        raise ValueError("Unreviewed runtime licenses: " + ", ".join(sorted(unpinned)))
    exemptions = review.get("exemptions", {})
    if not isinstance(exemptions, dict):
        raise ValueError("Invalid review exemptions")
    for ref, reason in exemptions.items():
        if (
            ref not in files
            or ref in covered
            or not isinstance(reason, str)
            or not reason.strip()
        ):
            raise ValueError(f"Invalid exemption: {ref}")
    missing = files.keys() - covered - exemptions.keys()
    if missing:
        raise ValueError("Unreviewed files: " + ", ".join(sorted(missing)))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("native", "web", "bom", "review"):
        parser.add_argument(f"--{name}", type=Path, required=True)
    args = parser.parse_args()
    try:
        audit(
            args.native,
            args.web,
            args.bom.read_bytes(),
            json.loads(args.review.read_bytes()),
        )
    except (OSError, KeyError, TypeError, ValueError) as error:
        parser.error(str(error))


if __name__ == "__main__":
    main()
