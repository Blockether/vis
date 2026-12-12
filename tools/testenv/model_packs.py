#!/usr/bin/env python3
"""Download and stage the pinned speech and decision model packs."""

import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import tarfile
import tempfile
import zipfile

ROOT = Path(__file__).resolve().parents[2]
SPEECH = json.loads((ROOT / "crates/inference/vis-inference/speech-manifest.json").read_text())


class AssetsUnavailable(Exception):
    """The network or offline cache cannot supply an asset."""


def verified(file, sha):
    if not file.is_file():
        return False
    with file.open("rb") as source:
        return hashlib.file_digest(source, "sha256").hexdigest() == sha


def download(root, spec, offline):
    target = root / spec["sha256"]
    if verified(target, spec["sha256"]):
        return target
    if target.exists():
        raise ValueError(f"Checksum mismatch: {target}")
    if offline:
        raise AssetsUnavailable(f"Not in the cache: {spec['url']}")
    with tempfile.TemporaryDirectory(dir=root) as tmp:
        part = Path(tmp) / "download"
        result = subprocess.run([
            "curl", "--fail", "--silent", "--show-error", "--location", "--proto", "=https",
            "--proto-redir", "=https", "--connect-timeout", "10", "--max-time", "900",
            "--output", str(part), spec["url"],
        ], check=False, capture_output=True, text=True)
        if result.returncode in {5, 6, 7, 18, 22, 28, 35, 52, 55, 56, 60}:
            raise AssetsUnavailable(f"{spec['url']}: {result.stderr.strip()}")
        result.check_returncode()
        if not verified(part, spec["sha256"]):
            raise ValueError(f"Checksum mismatch: {spec['url']}")
        part.replace(target)
    return target


def stage(cache, packs, offline):
    downloads, models = cache / "downloads", cache / "models"
    downloads.mkdir(parents=True, exist_ok=True)
    models.mkdir(exist_ok=True)
    for key in packs:
        asset, = (row for row in SPEECH if row["id"] == key)
        model = models / asset["install-dir"]
        if all((model / name).is_file() for name in asset["requires"]):
            continue
        messages = []
        for source in asset["sources"]:
            if source.get("is-token-required"):
                continue
            try:
                with tempfile.TemporaryDirectory(dir=models) as tmp:
                    stage = Path(tmp)
                    if source["kind"] == "archive":
                        archive = download(downloads, source, offline)
                        with tarfile.open(archive, "r:bz2") as packed:
                            packed.extractall(stage, filter="data")
                    else:
                        for file in source["files"]:
                            destination = stage / file["path"]
                            destination.parent.mkdir(parents=True, exist_ok=True)
                            destination.hardlink_to(download(downloads, file, offline))
                    tree = stage / asset["install-dir"]
                    if not tree.is_dir():
                        # Keep the temporary directory owner intact after publication.
                        tree = stage / "tree"
                        tree.mkdir()
                        for child in stage.iterdir():
                            if child != tree:
                                child.replace(tree / child.name)
                    for name in asset["requires"]:
                        if not (tree / name).is_file():
                            raise ValueError(f"The pinned archive has no {name}")
                    tree.replace(model)
            except AssetsUnavailable as error:
                messages.append(str(error))
            else:
                break
        else:
            raise AssetsUnavailable(f"Cannot stage {key}: " + "; ".join(messages))
    return models


def stage_laya(cache, offline):
    manifest = json.loads((ROOT / "crates/inference/vis-inference/decisions-manifest.json").read_text())
    model, = (row for row in manifest if row["id"] == "laya-typed-decisions")
    asset = model["artifacts"]["inference-int8"]
    base = cache / "decision-models"
    install = base / model["id"] / model["revision"] / "inference-int8"
    marker = install / ".vis-verified"
    if (marker.is_file() and marker.read_text().strip() == asset["sha256"]
            and all((install / name).is_file() for name in asset["requires"])):
        return base, model
    (cache / "downloads").mkdir(parents=True, exist_ok=True)
    archive = download(cache / "downloads", asset, offline)
    if archive.stat().st_size != asset["bytes"]:
        raise ValueError(f"Incorrect archive size: {asset['file']}")
    install.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=install.parent) as tmp, zipfile.ZipFile(archive) as packed:
        tree = Path(tmp) / "model"
        if sorted(packed.namelist()) != sorted(asset["requires"]):
            raise ValueError(f"Incorrect entries: {asset['file']}")
        for name in asset["requires"]:
            if Path(name).is_absolute() or ".." in Path(name).parts:
                raise ValueError(f"Invalid entry path: {name}")
            path = tree / name
            path.parent.mkdir(parents=True, exist_ok=True)
            with packed.open(name) as source, path.open("wb") as target:
                shutil.copyfileobj(source, target)
        (tree / marker.name).write_text(asset["sha256"] + "\n")
        tree.replace(install)
    return base, model
