#!/usr/bin/env python3
r"""Run the official Compact-Bench scorers without a model or network access.

Fetch the pinned commit from https://github.com/cai-jianfeng/compact-bench
into a local Git repository. From the pinned dataset revision at
https://huggingface.co/datasets/caijanfeng/compact-bench, download the input
files with paths intact (not Git LFS pointers). Then run, with Python 3.12+:

    python3 tools/bench/compact_bench.py --upstream /tmp/compact-bench \
        --data /tmp/compact-data --output /tmp/compact-results

Revisions and required paths are listed in --help. Use a new output directory
on each run. Each track keeps its official reports under its own subdirectory.
"""

import argparse
import hashlib
import io
import json
from pathlib import Path
import subprocess
import sys
import tarfile
import tempfile

SOURCE_REVISION = "9dd9a3f5a91b2de5acdf56cee2fc0a4d16dcefc5"
DATASET = "caijanfeng/compact-bench"
DATA_REVISION = "ff20521e6a2293ba74317efb076f0c338ca5fb6b"
# SHA256SUMS at DATA_REVISION.
INPUTS = {
    "production": (
        "e3/chains.jsonl", "bb3460c1130c34147bcb359d9ba117c7009b9bd3e2f7933126b093f57426cccd",
    ),
    "retention": (
        "e2/sessions.jsonl", "5137e63af45513c1b8b7d40960735a8e545e887299ea422562443f58a97d4c09",
    ),
}


def snapshot_source(repo, destination):
    """Use the pinned Git object, not mutable checkout files."""
    archive = subprocess.check_output([
        "git", "--no-replace-objects", "--no-lazy-fetch", "-C", str(repo),
        "archive", "--format=tar", SOURCE_REVISION, "run.py", "harness",
    ])
    with tarfile.open(fileobj=io.BytesIO(archive)) as source:
        source.extractall(destination, filter="data")


def run(args):
    tracks = tuple(INPUTS) if args.track == "both" else (args.track,)
    mirror = args.data.resolve()
    hashes = {}
    for track in tracks:
        relative, expected = INPUTS[track]
        path = mirror / relative
        with path.open("rb") as stream:
            digest = hashlib.file_digest(stream, "sha256").hexdigest()
        if digest != expected:
            raise ValueError(f"SHA-256 mismatch for {path}: expected {expected}, got {digest}")
        hashes[relative] = digest

    output = args.output.resolve()
    with tempfile.TemporaryDirectory(prefix="vis-compact-source-") as temp:
        source = Path(temp)
        snapshot_source(args.upstream, source)
        # Upstream retention resumes in-place; never mix different runs.
        output.mkdir(parents=True, exist_ok=False)
        # The pinned mirror mode fails on missing data instead of downloading.
        env = {"CB_DATA_MIRROR": str(mirror), "PYTHONNOUSERSITE": "1"}
        for track in tracks:
            command = [
                sys.executable, "-I", str(source / "run.py"), "--track", track,
                "--dataset", DATASET, "--revision", DATA_REVISION,
                "--output", str(output / track),
            ]
            if track == "retention":
                command.append("--baseline-only")
            subprocess.run(command, cwd=source, env=env, check=True)

    manifest = {
        "source_revision": SOURCE_REVISION,
        "dataset": DATASET,
        "data_revision": DATA_REVISION,
        "tracks": tracks,
        "sha256": hashes,
    }
    (output / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")


def main(argv=None):
    parser = argparse.ArgumentParser(
        description="Run the official Compact-Bench no-model tracks offline.",
        epilog=(f"Git revision: {SOURCE_REVISION}. "
                f"Dataset: https://huggingface.co/datasets/{DATASET}/tree/{DATA_REVISION}"),
    )
    parser.add_argument("--upstream", type=Path, required=True, help="local Compact-Bench Git repository")
    parser.add_argument(
        "--data", type=Path, required=True, help="local mirror of e3/chains.jsonl and e2/sessions.jsonl",
    )
    parser.add_argument(
        "--output", type=Path, required=True, help="new directory for official results and manifest",
    )
    parser.add_argument("--track", choices=("both", *INPUTS), default="both")
    args = parser.parse_args(argv)
    try:
        run(args)
    except (OSError, ValueError, subprocess.CalledProcessError, tarfile.TarError) as error:
        parser.exit(1, f"Compact-Bench failed: {error}\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
