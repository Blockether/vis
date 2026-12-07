"""Isolated decision worker stand-in: publish an existing FP32 graph, not trained weights."""

import hashlib
import json
import os
from pathlib import Path
import sys
import time
import zipfile

assert sys.argv[1:4] == ["-I", "-m", "blockether.vis_decisions._worker"]
assert os.environ["HF_HUB_OFFLINE"] == os.environ["TRANSFORMERS_OFFLINE"] == "1"
assert os.environ["CUDA_VISIBLE_DEVICES"] == "" and "PYTHONPATH" not in os.environ
spec = json.loads(Path(sys.argv[4]).read_text())
assert all(Path(spec[key]).parent == Path.cwd() / "input"
           for key in ("train_data", "eval_data", "training_config", "validation_policy"))
assert Path(spec["checkpoint"], "PROVENANCE.json").is_file()
print(json.dumps({"stage": "training", "step": 1, "max_steps": 3, "private": spec["checkpoint"]}), flush=True)
if json.loads(Path(spec["training_config"]).read_text()).get("hold"):
    time.sleep(60)
model, = Path.cwd().parents[1].glob(f"{spec['model_id']}/*/inference")
manifest = json.loads((model / "PROVENANCE.json").read_text())
with zipfile.ZipFile(spec["archive"], "w", allowZip64=True) as archive:
    for name in sorted((*manifest["files"], "LICENSE.txt", "PROVENANCE.json")):
        archive.write(model / name, name)
checkpoint = Path(spec["output_dir"], "checkpoint")
checkpoint.mkdir(parents=True)
(checkpoint / "PROVENANCE.json").write_text("{}")
with open(spec["archive"], "rb") as archive:
    digest = hashlib.file_digest(archive, "sha256").hexdigest()
Path(spec["result"]).write_text(json.dumps({
    "sha256": digest, "bytes": Path(spec["archive"]).stat().st_size,
    "decision_accuracy": 0.875, "action_accuracy": 0.75,
}))
