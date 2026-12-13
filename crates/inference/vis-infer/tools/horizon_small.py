# /// script
# dependencies = ["numpy==2.5.5", "safetensors==0.8.0"]
# ///
"""Build a local Horizon Small classifier from pinned upstream files."""

import argparse
import hashlib
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import urllib.request


REPO = "Horizon-Labs/prompt-injection-guard-small"
REVISION = "e06f9626dc214338093993e1ac7a6bc687b1a555"
FILES = {
    "config.json": "d6264037c9aa4b3d821c1c9a0329572033adbdb622788ecca91c3636066d9622",
    "tokenizer.json": "d7b0f29200689f4cfd05500ca27aefde6b640efed487b8d9f8f7005beeac61b1",
    "model.safetensors": "f60c7f0cb7af48f610ae0f20e799f5f3e4c18765b5a02d82f832672c905ecfe0",
}


def stage(directory, source):
    """Verify private copies before parsing any of the three inputs."""
    for name, expected in FILES.items():
        url = f"https://huggingface.co/{REPO}/resolve/{REVISION}/{name}"
        digest = hashlib.sha256()
        stream = (source / name).open("rb") if source else urllib.request.urlopen(url, timeout=90)
        with stream as src:
            with (directory / name).open("xb") as out:
                while chunk := src.read(1024 * 1024):
                    if out.tell() + len(chunk) > 600 * 1024 * 1024:
                        raise SystemExit(f"{name}: exceeds download limit")
                    digest.update(chunk)
                    out.write(chunk)
        if digest.hexdigest() != expected:
            raise SystemExit(f"{name}: SHA-256 does not match {REPO} at {REVISION}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("home", type=Path, help="Vis home directory")
    parser.add_argument("--source", type=Path, help="read upstream files from this directory instead of downloading")
    args = parser.parse_args()
    if sys.version_info[:3] != (3, 14, 6):
        parser.error("use uv run -p 3.14.6 for the expected Unicode tables")
    model = args.home / "models" / "injection.vbrt"
    if model.exists():
        parser.error(f"not replacing {model}")
    model.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=model.parent) as temp:
        directory = Path(temp)
        stage(directory, args.source)
        output = directory / model.name
        converter = Path(__file__).with_name("convert_modern.py")
        subprocess.run([sys.executable, converter, directory, output], check=True)
        with output.open("rb") as f:
            pin = hashlib.file_digest(f, "sha256").hexdigest()
        # Publish only a complete file. Never replace a concurrent install.
        os.link(output, model)
    print(f"Installed {model}. Set these global keys and restart the gateway:")
    print(f"jail:\n  injection_guard: model\n  injection_model_sha256: '{pin}'")


if __name__ == "__main__":
    main()
