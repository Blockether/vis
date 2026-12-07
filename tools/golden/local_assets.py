"""Stage optional checked model packs for golden HTTP scenarios."""
import argparse
import json
import os
from pathlib import Path
import runpy
import shutil
import tempfile
import zipfile


ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / "target/cover-assets"
MANIFESTS = ROOT / "crates/inference/vis-inference-catalog"
SPEECH_PACKS = {
    "batch": ("parakeet-tdt-0.6b-v3-int8", "piper-en_US-kristin-medium"),
    "live": ("vibevoice-asr-streaming-1.5b-int8", "pocket-tts-int8", "pocket-voice-clips"),
}
TRAINING_MODEL = "gliner2.5-small"
DECISION_PACKS = {
    "decisions": ("laya-typed-decisions", "inference-int8"),
    "decision-training": (TRAINING_MODEL, "training"),
}
PROFILES = (*SPEECH_PACKS, *DECISION_PACKS, "decision-register")


def manifest(name):
    return json.loads((MANIFESTS / f"{name}-manifest.json").read_text())


def decision_model(name):
    model, = (row for row in manifest("decisions") if row["id"] == name)
    return model


def decision_upload_spec():
    return decision_model(TRAINING_MODEL)["artifacts"]["inference"]


def decision_pack(profile):
    name, kind = DECISION_PACKS[profile]
    model = decision_model(name)
    return Path(name) / model["revision"] / kind, model["artifacts"][kind]


def complete_decision_pack(source, artifact):
    marker = source / ".vis-verified"
    return (marker.is_file() and marker.read_text().strip() == artifact["sha256"]
            and all((source / file).is_file() for file in artifact["requires"]))


def decision_upload_path(cache=CACHE):
    return cache / "downloads" / decision_upload_spec()["sha256"]


def runner_env(profile):
    """Pass test assets to the HTTP runner, not to the gateway process."""
    return {"VIS_TEST_DECISION_ARCHIVE": str(decision_upload_path()) if profile == "decision-register" else ""}


def staged_links(profile, cache=CACHE):
    """Return verified-stage paths and their destinations inside a test home."""
    if profile in SPEECH_PACKS:
        packs = {row["id"]: row for row in manifest("speech")}
        links = []
        for name in SPEECH_PACKS[profile]:
            spec = packs[name]
            path = Path("models") / spec["install-dir"]
            source = cache / path
            if not all((source / file).is_file() for file in spec["requires"]):
                return None
            links.append((source, path))
        return links
    if profile == "decision-register":
        path = decision_upload_path(cache)
        return [] if path.is_file() and path.stat().st_size == decision_upload_spec()["bytes"] else None
    if profile in DECISION_PACKS:
        path, artifact = decision_pack(profile)
        source = cache / "decision-models" / path
        return [(source, Path("models/decisions") / path)] if complete_decision_pack(source, artifact) else None
    raise ValueError(f"unknown golden model stage: {profile}")


def link_models(state, links):
    """Keep job and registry writes in the disposable home."""
    for source, relative in links:
        path = state / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.symlink_to(source, target_is_directory=True)


def gateway_env(home, profile):
    """Enable the prepared offline trainer with small approved inputs."""
    if profile != "decision-training":
        return {}
    python = os.getenv("VIS_GOLDEN_TRAINING_PYTHON")
    if not python or not Path(python).is_file() or not os.access(python, os.X_OK):
        raise ValueError("Set VIS_GOLDEN_TRAINING_PYTHON to the prepared offline trainer.")
    root = home / "approved-training"
    root.mkdir()
    question = {"type": "choice", "instructions": "Choose intent",
                "criteria": ["refund_request", "order_status", "other"]}
    sample = {"state": "Please refund this purchase", "question": question, "target": 0, "action": 1}
    for name, value in {
        "train.jsonl": sample | {"state": "Please refund my order"},
        "eval.jsonl": sample,
        "config.json": {"epochs": 1, "max_steps": 1, "encoder_lr": 0.00001, "task_lr": 0.0005},
        "policy.json": {"min_decision_accuracy": 0, "min_action_accuracy": 0},
    }.items():
        (root / name).write_text(json.dumps(value) + "\n")
    # Keep the venv path. Resolving its Python symlink loses its packages.
    return {"VIS_DECISION_TRAINING_PYTHON": str(Path(python).absolute()),
            "VIS_DECISION_TRAINING_DATA_ROOT": str(root), "VIS_DECISION_TRAINING_THREADS": "2"}


def stage_training(voice, offline):
    path, artifact = decision_pack("decision-training")
    destination = CACHE / "decision-models" / path
    if complete_decision_pack(destination, artifact):
        return
    downloads = CACHE / "downloads"
    downloads.mkdir(parents=True, exist_ok=True)
    archive = voice["download"](downloads, artifact, offline)
    if archive.stat().st_size != artifact["bytes"]:
        raise ValueError("Incorrect training archive size")
    destination.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=destination.parent) as temp, zipfile.ZipFile(archive) as packed:
        tree = Path(temp) / "model"
        if sorted(packed.namelist()) != sorted(artifact["requires"]):
            raise ValueError("Incorrect training archive entries")
        for name in artifact["requires"]:
            if Path(name).is_absolute() or ".." in Path(name).parts:
                raise ValueError("Unsafe training archive path")
            file = tree / name
            file.parent.mkdir(parents=True, exist_ok=True)
            with packed.open(name) as source, file.open("wb") as target:
                shutil.copyfileobj(source, target)
        (tree / ".vis-verified").write_text(artifact["sha256"] + "\n")
        tree.rename(destination)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("profile", choices=PROFILES)
    parser.add_argument("--offline", action="store_true")
    args = parser.parse_args()
    voice = runpy.run_path(str(ROOT / "tools/e2e/voice.py"))
    if args.profile == "decisions":
        voice["stage_laya"](CACHE, args.offline)
    elif args.profile == "decision-training":
        stage_training(voice, args.offline)
    elif args.profile == "decision-register":
        downloads = CACHE / "downloads"
        downloads.mkdir(parents=True, exist_ok=True)
        voice["download"](downloads, decision_upload_spec(), args.offline)
    else:
        voice["stage"](CACHE, SPEECH_PACKS[args.profile], args.offline)
    print(f"Staged {args.profile} model packs in {CACHE}")


if __name__ == "__main__":
    main()
