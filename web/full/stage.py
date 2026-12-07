"""Build the browser inference assets from verified, staged packages."""

import argparse
import base64
from contextlib import ExitStack
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import shutil
import subprocess
import tarfile
import tempfile
import zipfile

ROOT = Path(__file__).resolve().parents[2]
CATALOG = ROOT / "crates/inference/vis-inference-catalog/speech-manifest.json"
DECISIONS = ROOT / "crates/inference/vis-inference-catalog/decisions-manifest.json"
LAYA = "laya-typed-decisions"
PIPER_SAMPLES = "voice-samples"
ORT_LOCK = ROOT / "web/onnxruntime.lock.json"
ESPEAK_LOCK = ROOT / "web/espeak.lock.json"
PROFILES = {"piper", "parakeet", "pocket-tts"}
VIBE = "vibevoice-realtime-0.5b-int8"


def digest(path):
    with path.open("rb") as source:
        return hashlib.file_digest(source, "sha256").hexdigest()


def check(path, pin):
    if path.stat().st_size != pin["bytes"] or digest(path) != pin["sha256"]:
        raise ValueError(f"File does not match the pin: {path.name}")


def package(source, lock, dest, npm=False):
    dest.mkdir(parents=True, exist_ok=True)
    files = json.loads(lock.read_text())["files"]
    for name, pin in files.items():
        path = source / "dist" / name if npm and name != "LICENSE" else source / name
        check(path, pin)
        shutil.copyfile(path, dest / name)
    return files


def npm_source(name, lock, temp, dist):
    pins = json.loads(lock.read_text())
    work = Path(temp.enter_context(tempfile.TemporaryDirectory(prefix="vis-web-package-")))
    archive_name = subprocess.check_output(
        ["npm", "pack", f'{name}@{pins["version"]}', "--silent", "--pack-destination", str(work)],
        text=True,
    ).strip()
    archive = work / Path(archive_name).name
    with archive.open("rb") as source:
        integrity = "sha512-" + base64.b64encode(hashlib.file_digest(source, "sha512").digest()).decode()
    if pins["integrity"] != integrity:
        raise ValueError(f"Package does not match the pin: {name}")
    root = work / "package"
    (root / "dist").mkdir(parents=True)
    with tarfile.open(archive, "r:gz") as stream:
        for file in pins["files"]:
            dest = root / file if file == "LICENSE" else root / "dist" / file
            with dest.open("wb") as output:
                shutil.copyfileobj(stream.extractfile(dest.relative_to(work).as_posix()), output)
    return root / "dist" if dist else root


def model(archive, row, models):
    check(archive, next(source for source in row["sources"]
                        if source["sha256"] == archive.name and source["kind"] == "archive"))
    result = {}
    required = set(row["requires"])
    piper = row.get("engine") == "piper"
    with tarfile.open(archive, "r|bz2") as stream:
        for entry in stream:
            member = PurePosixPath(entry.name)
            if member.is_absolute() or ".." in member.parts:
                raise ValueError("Invalid model archive path")
            name = PurePosixPath(*member.parts[1:]).as_posix()
            if not (name in required or piper and (name.endswith(".onnx.json") or name.startswith("espeak-ng-data/"))):
                continue
            if entry.isdir() and name.startswith("espeak-ng-data/"):
                continue
            if not entry.isfile() or name in result:
                raise ValueError("Invalid model archive member")
            with tempfile.NamedTemporaryFile(dir=models, delete=False) as pending:
                path = Path(pending.name)
                try:
                    shutil.copyfileobj(stream.extractfile(entry), pending)
                    pending.flush()
                    pin = digest(path)
                    result[name] = {"sha256": pin, "bytes": entry.size}
                    path.chmod(0o644)
                    path.replace(models / pin)
                finally:
                    path.unlink(missing_ok=True)
    if not required <= result.keys() or piper and not any(name.endswith(".onnx.json") for name in result):
        raise ValueError("Incomplete model archive")
    return result


def laya(archives, models):
    row = next(row for row in json.loads(DECISIONS.read_text()) if row["id"] == LAYA)
    pin = row["artifacts"]["inference-int8"]
    if not archives or not (archive := archives / pin["sha256"]).is_file():
        return None
    check(archive, pin)
    result = {}
    with zipfile.ZipFile(archive) as stream:
        if sorted(stream.namelist()) != sorted(pin["requires"]):
            raise ValueError("Invalid Laya archive entries")
        for name in pin["requires"]:
            if PurePosixPath(name).is_absolute() or ".." in PurePosixPath(name).parts:
                raise ValueError("Invalid Laya archive path")
            entry = stream.getinfo(name)
            with tempfile.NamedTemporaryFile(dir=models, delete=False) as pending:
                path = Path(pending.name)
                try:
                    with stream.open(entry) as source:
                        shutil.copyfileobj(source, pending)
                    pending.flush()
                    sha = digest(path)
                    result[name] = {"sha256": sha, "bytes": entry.file_size}
                    path.chmod(0o644)
                    path.replace(models / sha)
                finally:
                    path.unlink(missing_ok=True)
    return result


def split_model(cache, row, models):
    if not cache:
        return None
    pins = {file["path"]: file for file in row["sources"][0]["files"]}
    if set(pins) != set(row["requires"]):
        raise ValueError("Invalid split model manifest")
    if not all((cache / pin["sha256"]).is_file() for pin in pins.values()):
        return None
    for pin in pins.values():
        path = cache / pin["sha256"]
        check(path, pin)
        target = models / path.name
        if not target.is_file() or target.stat().st_size != pin["bytes"] or digest(target) != path.name:
            with tempfile.NamedTemporaryFile(dir=models, delete=False) as pending:
                copy = Path(pending.name)
                try:
                    with path.open("rb") as source:
                        shutil.copyfileobj(source, pending)
                    pending.flush()
                    copy.chmod(0o644)
                    copy.replace(target)
                finally:
                    copy.unlink(missing_ok=True)
    return {name: {"sha256": pin["sha256"], "bytes": pin["bytes"]} for name, pin in pins.items()}


def recorded_laya(recording):
    exchanges = json.loads(recording.read_text())["exchanges"]
    response, = (row["response"] for row in exchanges
                 if row["request"]["method"] == "GET" and row["request"]["path"] == "/v1/decisions/models")
    model, = (row for row in response["body"]["json"]["models"] if row["model_ref"] == LAYA)
    return model["variants"]["int8"]["installed"]


def main(out=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ort", type=Path, default=os.environ.get("VIS_ORT_WEB_DIST"), help="pinned onnxruntime-web dist directory")
    parser.add_argument("--espeak", type=Path, default=os.environ.get("VIS_ESPEAK_WEB_PACKAGE"), help="pinned espeak-ng package directory")
    parser.add_argument("--archives", type=Path, default=os.environ.get("VIS_WEB_MODEL_ARCHIVES"), help="optional golden downloads directory (digest file names)")
    parser.add_argument("--model-files", type=Path, default=os.environ.get("VIS_WEB_MODEL_FILES"), help="optional split model files (digest file names)")
    parser.add_argument("--recorded-media", type=Path, help="match Laya installation in the media recording")
    parser.add_argument("--out", type=Path, default=out, required=out is None)
    args = parser.parse_args([] if out is not None else None)
    root = args.out / "inference"
    with ExitStack() as temp:
        ort_path = args.ort or npm_source("onnxruntime-web", ORT_LOCK, temp, dist=True)
        espeak_path = args.espeak or npm_source("espeak-ng", ESPEAK_LOCK, temp, dist=False)
        package(ort_path, ORT_LOCK, root / "ort")
        shutil.copyfile(ROOT / "web/full/LICENSE.onnxruntime", root / "ort/LICENSE")
        espeak = package(espeak_path, ESPEAK_LOCK, root / "espeak", npm=True)
    models = root / "models"
    models.mkdir(exist_ok=True)
    rows = [row for row in json.loads(CATALOG.read_text()) if row.get("engine") in PROFILES or row["id"] in {"pocket-voice-clips", PIPER_SAMPLES, VIBE}]
    catalog = {}
    packs = {}
    for row in rows:
        key = row["id"]
        catalog[key] = {name: row[name] for name in ("engine", "voice", "voices", "license", "notice", "attribution", "source-url", "is-opt-in") if name in row}
        if key == VIBE:
            if split := split_model(args.model_files, row, models):
                print(f"Stage browser model {key}", flush=True)
                packs[key] = split
            continue
        if not args.archives:
            continue
        for source in row["sources"]:
            path = args.archives / source["sha256"]
            if source["kind"] == "archive" and path.is_file():
                print(f"Stage browser model {key}", flush=True)
                packs[key] = model(path, row, models)
                break
    recorded = None if args.recorded_media is None else recorded_laya(args.recorded_media)
    if recorded is not False:
        if decision := laya(args.archives, models):
            packs[LAYA] = decision
        elif recorded:
            raise ValueError("Stage the pinned Laya INT8 pack for the media recording.")
    gliner = next(row for row in json.loads(DECISIONS.read_text()) if row["id"] == "gliner2.5-small")
    archive = gliner["artifacts"]["inference"]
    pin = {"id": gliner["id"], "revision": gliner["revision"],
           **{key: archive[key] for key in ("bytes", "sha256", "requires")}}
    (root / "gliner-pin.js").write_text("export default " + json.dumps(pin) + ";\n")
    (root / "manifest.json").write_text(json.dumps({"espeak": espeak, "packs": packs}) + "\n")
    samples = [name.removesuffix(".wav") for name in packs.get(PIPER_SAMPLES, {})]
    (root / "catalog.js").write_text("export default " + json.dumps({"models": catalog, "packs": list(packs), "piper_samples": samples}) + ";\n")


if __name__ == "__main__":
    main()
