"""Build one VoxCPM2 LoRA run from reviewed PL and EN pairs."""

import argparse
import csv
import hashlib
import json
import wave
from pathlib import Path


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def prepare(table, anchor, base, upstream, out):
    anchor_hash = digest(anchor)
    audio_seen = {anchor_hash}
    texts = set()
    groups = {}
    splits = {"train": [], "val": []}
    audit = []
    with table.open(encoding="utf-8", newline="") as stream:
        for row in csv.DictReader(stream):
            split, lang, group = (row[k].strip() for k in ("split", "lang", "group"))
            text = row["text"].strip()
            key = "".join(c for c in text.casefold() if c.isalnum())
            path = (table.parent / row["audio"]).resolve()
            if row["approved"] != "yes" or row["anchor_sha256"] != anchor_hash:
                raise ValueError(f"Unreviewed clip or wrong voice: {path}")
            if not group or groups.setdefault(group, split) != split:
                raise ValueError(f"Group crosses splits: {group}")
            if (
                lang not in ("en", "pl")
                or split not in splits
                or not key
                or key in texts
            ):
                raise ValueError(f"Bad label or repeated text: {row}")
            with wave.open(str(path)) as clip:
                frames = clip.getnframes()
                if (clip.getnchannels(), clip.getsampwidth(), clip.getframerate()) != (
                    1,
                    2,
                    48000,
                ):
                    raise ValueError(f"Expected mono PCM16 at 48 kHz: {path}")
                pcm = clip.readframes(frames)
                if len(pcm) != frames * 2 or not any(pcm):
                    raise ValueError(f"Empty or truncated clip: {path}")
            fingerprint = hashlib.sha256(pcm).hexdigest()
            if fingerprint in audio_seen or digest(path) == anchor_hash:
                raise ValueError(f"Duplicate audio: {path}")
            audio_seen.add(fingerprint)
            texts.add(key)
            splits[split].append((lang, {"audio": str(path), "text": text}))
            audit.append(dict(row, pcm_sha256=fingerprint, seconds=frames / 48000))
    for split, rows in splits.items():
        counts = [sum(label == lang for label, _ in rows) for lang in ("pl", "en")]
        if not counts[0] or counts[0] != counts[1]:
            raise ValueError(f"Need equal PL and EN counts in {split}: {counts}")
    config = upstream / "conf/voxcpm_v2/voxcpm_finetune_lora.yaml"
    params = {
        "pretrained_path": base.resolve(),
        "train_manifest": out / "train.jsonl",
        "val_manifest": out / "val.jsonl",
        "save_path": out / "weights",
        "tensorboard": out / "logs",
    }
    lines = []
    for line in config.read_text().splitlines():
        key = line.partition(":")[0]
        if key in params:
            line = f"{key}: {json.dumps(str(params.pop(key).resolve()))}"
        lines.append(line)
    if params:
        raise ValueError(f"Missing config keys: {list(params)}")
    out.mkdir(parents=True)
    for split, rows in splits.items():
        (out / f"{split}.jsonl").write_text(
            "".join(json.dumps(r) + "\n" for _, r in rows)
        )
    (out / "audit.json").write_text(json.dumps(audit, indent=2))
    (out / "train.yaml").write_text("\n".join(lines) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("table", "anchor", "base", "upstream", "out"):
        parser.add_argument(name, type=Path)
    prepare(**vars(parser.parse_args()))
