"""Stage transcription resources or check their exact bytes in an SDK, IPA or AAB."""

import argparse
import hashlib
import json
import re
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
INFERENCE = ROOT / "crates/gateway/vis-inference"
NATIVE = ROOT / "crates/gateway/vis-inference-c"
FASTTEXT = b"""Language identification: lid.176.ftz by Facebook AI Research (unchanged).
https://fasttext.cc/docs/en/language-identification.html
CC BY-SA 3.0: https://creativecommons.org/licenses/by-sa/3.0/
"""


def resources():
    pins = json.loads((INFERENCE / "speech-manifest.json").read_bytes())
    models = []
    credits = [
        (NATIVE / "NOTICE").read_bytes(),
        (NATIVE / "LICENSE-tstt").read_bytes(),
        FASTTEXT,
    ]
    for engine, license_id in (("gigaam", "MIT"), ("fireredvad", "Apache-2.0")):
        (pin,) = (p for p in pins if p["engine"] == engine)
        (source,) = pin["sources"]
        files = source["files"]
        (terms,) = (f for f in files if f["path"] == "LICENSE.txt")
        (weight,) = (f for f in files if f["path"] != "LICENSE.txt")
        text = (INFERENCE / "licenses" / f"{engine}.txt").read_bytes()
        if (
            source["kind"] != "files"
            or pin["license"] != license_id
            or sorted(pin["requires"]) != sorted(f["path"] for f in files)
            or terms["bytes"] != len(text)
            or terms["sha256"] != hashlib.sha256(text).hexdigest()
            or "int8 conversion" not in pin["attribution"].lower()
        ):
            raise ValueError(f"Invalid transcription license or inventory: {engine}")
        model = {
            k: pin[k]
            for k in ("id", "install-dir", "license", "source-url", "attribution")
        }
        model["version"] = pin["source-url"].split("/tree/")[1]
        model["files"] = files
        models.append(model)
        notice = f"Modified file: {weight['path']}\n{pin['attribution']}\nSource: {pin['source-url']}\n"
        credits.extend([notice.encode(), text])
    return {
        "models.json": (json.dumps(models, indent=2) + "\n").encode(),
        "LICENSE": (ROOT / "LICENSE").read_bytes(),
        "THIRD_PARTY_NOTICES.txt": b"\n---\n".join(credits),
    }


def stage(directory):
    directory.mkdir(parents=True, exist_ok=True)
    for name, data in resources().items():
        (directory / name).write_bytes(data)
    verify(directory)


def verify(path):
    expected = resources()
    if path.is_dir():
        for name, data in expected.items():
            item = path / name
            if item.is_symlink() or not item.is_file() or item.read_bytes() != data:
                raise ValueError(f"Missing or changed SDK resource: {name}")
        return
    with zipfile.ZipFile(path) as archive:
        names = archive.namelist()
        if path.suffix == ".ipa":
            (base,) = {
                name.split("/", 2)[1]
                for name in names
                if re.match(r"Payload/[^/]+[.]app/", name)
            }
            prefix = f"Payload/{base}/"
        elif path.suffix == ".aab":
            prefix = "base/assets/"
        else:
            raise ValueError("Expected an SDK directory, IPA or AAB")
        for name, data in expected.items():
            member = prefix + name
            if (
                names.count(member) != 1
                or archive.getinfo(member).file_size != len(data)
                or archive.read(member) != data
            ):
                raise ValueError(f"Missing or changed app resource: {member}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    parser.add_argument("path", type=Path)
    args = parser.parse_args()
    if args.check:
        verify(args.path)
    else:
        stage(args.path)
