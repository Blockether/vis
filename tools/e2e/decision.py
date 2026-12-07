#!/usr/bin/env python3
"""Check real local decision graphs and offline training job management."""

import argparse
import json
from math import isclose, isfinite
from pathlib import Path
import sys
import tempfile
import time
import uuid

from voice import LIVE, ROOT, data, request

GLINER = "gliner2.5-small"
MODELS = ((GLINER, "int8"), ("decision2.0-kai-0.6b", "int8"), ("d3-edge", "fp32"))
JOBS = "/v1/decisions/training/jobs"
CATALOG = "/v1/decisions/models"
ALIASES = "/v1/decisions/aliases"


def prediction(host, model, precision, revision, reference=None):
    row = data(host, "/v1/systemone", {
        "model": model, "precision": precision, "state": "Sunshine and a clear blue sky.",
        "questions": {"weather": {
            "type": "choice", "instructions": "Describe the weather.", "criteria": ["sunny", "rainy"],
        }},
    })
    routing = {"model": model, "model_ref": reference or model, "revision": revision}
    if precision == "int8":
        routing["precision"] = precision
    assert row["routing"] == routing and row["usage"]["input_tokens"] > 0, row
    answer = row["answers"]["weather"]
    assert answer["choice"] == "sunny", row
    scores = answer["probabilities"]
    assert set(scores) == {"sunny", "rainy"}, row
    assert all(isfinite(x) and 0 <= x <= 1 for x in scores.values()), row
    assert isclose(sum(scores.values()), 1, abs_tol=0.00001), row
    print(f"{model} {precision}: {scores}", flush=True)
    return row


def wait(host, job, statuses=None, *, stage=None, timeout=90):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        with request(host, f"{JOBS}/{job}", expected=(200, 202)) as reply:
            row = json.load(reply)
        if (statuses and row["status"] in statuses) or (stage and row["stage"] == stage):
            return row
        if row["status"] in {"completed", "cancelled", "failed"}:
            break
        time.sleep(0.05)
    raise AssertionError(row)


def prepare(root, cache, manifest):
    models, approved = root / "models", root / "approved"
    models.mkdir()
    approved.mkdir()
    for model, precision in (*MODELS, (GLINER, "fp32")):
        kind = "inference-int8" if precision == "int8" else "inference"
        path = cache / model / manifest[model]["revision"] / kind
        if not (path / ".vis-verified").is_file():
            raise FileNotFoundError(f"Stage the pinned {model} {precision} with the Vis CLI: {path}")
        link = models / model
        if not link.exists():
            link.symlink_to(cache / model, target_is_directory=True)
    seed = str(uuid.uuid4())
    prior = models / "jobs" / seed
    checkpoint = prior / "output/checkpoint"
    checkpoint.mkdir(parents=True)
    (checkpoint / "PROVENANCE.json").write_text("{}")
    (prior / "status.json").write_text(json.dumps({
        "job_id": seed, "model_id": GLINER, "status": "completed", "stage": "completed",
    }))
    (approved / "train.jsonl").write_text("{}\n")
    (approved / "eval.jsonl").write_text("{}\n")
    (approved / "run.json").write_text("{}\n")
    (approved / "hold.json").write_text('{"hold":true}\n')
    (approved / "policy.json").write_text("{}\n")
    (approved / "redirect.json").symlink_to(approved / "run.json")
    worker = root / "fixture-worker"
    with worker.open("wb") as file:
        file.write(f"#!{sys.executable}\n".encode())
        file.write(Path(__file__).with_name("decision-worker.py").read_bytes())
    worker.chmod(0o700)
    body = {"model_id": GLINER, "source_job_id": seed, "train_data": "train.jsonl",
            "eval_data": "eval.jsonl", "training_config": "run.json", "validation_policy": "policy.json"}
    return models, body, {"VIS_DECISION_TRAINING_PYTHON": str(worker),
                          "VIS_DECISION_TRAINING_DATA_ROOT": str(approved)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=ROOT / "target/debug/vis")
    parser.add_argument("--sidecars", type=Path, required=True)
    parser.add_argument("--models", type=Path, required=True, help="Installed pinned decision tree")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.sidecars = args.sidecars.resolve(strict=True)
    args.text_only = True
    args.config = "{}\n"
    cache = args.models.resolve(strict=True)
    pinned = json.loads(Path(__file__).with_name("decision-pinned.json").read_text())
    manifest = {row["id"]: row for row in json.loads(
        (ROOT / "crates/inference/vis-inference-catalog/decisions-manifest.json").read_text())}
    with tempfile.TemporaryDirectory(prefix="vg-decisions-") as temp:
        root = Path(temp)
        models, body, env = prepare(root, cache, manifest)
        env.update(VIS_DECISION_MODELS_DIR=str(models), VIS_INFERENCE_LIB_DIR=str(args.sidecars))
        state, user = root / "state", root / "user"
        with LIVE["gateway"](args, state, user, extra_env=env) as host:
            for model, precision in MODELS:
                row = prediction(host, model, precision, manifest[model]["revision"])
                assert row == pinned["predictions"][model], (row, pinned["predictions"][model])
            data(host, JOBS, {**body, "training_config": "../run.json"}, expected=400)
            data(host, JOBS, {**body, "training_config": "redirect.json"}, expected=400)
            slow = data(host, JOBS, {**body, "training_config": "hold.json"}, expected=202)
            assert slow["status"] == "running" and slow["stage"] == "staging", slow
            job = slow["job_id"]
            row = wait(host, job, stage="training")
            assert row["step"] == 1 and row["max_steps"] == 3 and "private" not in row, row
            data(host, JOBS, body, expected=503)
            cancel = data(host, f"{JOBS}/{job}", method="DELETE", expected=202)
            assert cancel["status"] == "cancelling", cancel
            wait(host, job, {"cancelled"})
            assert data(host, f"{JOBS}/{job}", method="DELETE")["status"] == "deleted"
            data(host, f"{JOBS}/{job}", expected=404)
            run = data(host, JOBS, body, expected=202)["job_id"]
            done = wait(host, run, {"completed"})
            assert done["metrics"] == {"action_accuracy": 0.75, "decision_accuracy": 0.875}, done
            ref = done["model_ref"]
            assert ref.startswith("sha256-") and len(ref) == 71, done
            row = data(host, f"{CATALOG}/{ref}")
            assert row["installed"] and row["residency"] == "cold", row
            alias = f"{ALIASES}/test-model"
            data(host, alias, expected=404)
            assert data(host, alias, {"model_ref": ref}, method="PUT")["model_ref"] == ref
            data(host, alias, {"model_ref": ref}, method="PUT", expected=409)
            prediction(host, "test-model", "fp32", row["revision"], ref)
            assert data(host, f"{CATALOG}/{ref}")["residency"] == "ready"
        # Reproduce a persisted in-flight receipt without leaving a child process.
        interrupted = str(uuid.uuid4())
        path = models / "jobs" / interrupted
        path.mkdir()
        (path / "status.json").write_text(json.dumps({"job_id": interrupted, "model_id": GLINER,
                                                     "status": "running", "stage": "training"}))
        with LIVE["gateway"](args, state, user, extra_env=env, reuse=True) as host:
            assert data(host, f"{JOBS}/{run}") == done
            row = data(host, f"{JOBS}/{interrupted}")
            assert row["status"] == "failed" and row["stage"] == "interrupted", row
            assert data(host, alias)["model_ref"] == ref
        print("Offline trainer fixture: progress, busy, cancellation, registration, alias CAS and restart passed.",
              flush=True)


if __name__ == "__main__":
    main()
