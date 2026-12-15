# /// script
# dependencies = ["numpy==2.5.5", "safetensors==0.8.0"]
# ///
"""Stage the Horizon Small injection classifier as a Vis assets pack directory.

  uv run -p 3.14.6 crates/gateway/vis-inference-c/tools/horizon_small.py target/horizon-small-q8

Staging only. It writes a pack directory and a manifest fragment, installs nothing, changes no
configuration and uploads nothing: publishing is a separate manual step. The gateway reads
`~/.vis/models/injection.vbrt`, so moving a staged pack into a Vis home stays the gateway's job.

Staged files:

  horizon-small-q8.vbrt   INT8 VBRT for the C engine, converted from the pinned safetensors
  LICENSE.txt             upstream Apache-2.0 text, byte-identical
  NOTICE.txt              upstream NOTICE, byte-identical; it carries the mmBERT MIT notice
  MODEL-NOTICE            the "files were modified" statement Apache-2.0 section 4(b) requires
  horizon-small-q8.json   manifest fragment: bytes and sha256 of every file above

Every input is checked against a pinned sha256 before it is parsed, and the licence gate runs before
the converter: the Apache-2.0 text, a NOTICE that names the backbone and its MIT terms, and (when
downloading) metadata that reports this exact revision and no gate all have to hold. The output is
then checked against a pinned digest and the container header, so a staging run either produces the
byte-identical pack or stops with the two digests that differ.
"""

import argparse
import hashlib
import json
import os
import struct
import subprocess
import sys
import tempfile
import urllib.request
from pathlib import Path

REPO = "Horizon-Labs/prompt-injection-guard-small"
REVISION = "e06f9626dc214338093993e1ac7a6bc687b1a555"
# Every input the pack depends on, pinned at REVISION.
PINS = {
    "config.json": "d6264037c9aa4b3d821c1c9a0329572033adbdb622788ecca91c3636066d9622",
    "tokenizer.json": "d7b0f29200689f4cfd05500ca27aefde6b640efed487b8d9f8f7005beeac61b1",
    "model.safetensors": "f60c7f0cb7af48f610ae0f20e799f5f3e4c18765b5a02d82f832672c905ecfe0",
    "LICENSE": "cfc7749b96f63bd31c3c42b5c471bf756814053e847c10f3eb003417bc523d30",
    "NOTICE": "5ffe2383027c7510933df2e7055440edde8c96b67b7a58fb477f9632c72b9c14",
}
LIMIT = 600 * 1024 * 1024

ASSET_ID = "horizon-small-q8"
MODEL_FILE = "horizon-small-q8.vbrt"
MODEL_BYTES = 149311204
MODEL_SHA256 = "ac548794db5bca8aeaaf000985156ab771d8bf00fdf33e6ad9f0e4cb69bf1b0f"
# Header of the file this pin describes: version, tensor count, then the 16 hparams.
HEADER = (1, 185, (22, 384, 6, 1152, 256000, 1024, 1, 2, 256, 192, 64, 3, 2, 1, 0, 64))

MANIFEST_FILE = f"{ASSET_ID}.json"
NOTICE_FILE = "MODEL-NOTICE"
STAGED = (MODEL_FILE, "LICENSE.txt", "NOTICE.txt", NOTICE_FILE)
RELEASE = "https://github.com/Blockether/vis/releases/download/assets-pack"
RELEASE_NAMES = {
    MODEL_FILE: MODEL_FILE,
    "LICENSE.txt": f"{ASSET_ID}-LICENSE.txt",
    "NOTICE.txt": f"{ASSET_ID}-NOTICE.txt",
    NOTICE_FILE: f"{ASSET_ID}-MODEL-NOTICE",
}

APACHE_MARKERS = (
    "Apache License",
    "Version 2.0",
    "http://www.apache.org/licenses/LICENSE-2.0",
)
NOTICE_MARKERS = (
    "prompt-injection-guard-small",
    "Apache License, Version 2.0",
    "mmBERT",
    "MIT License",
)

ATTRIBUTION = (
    "prompt-injection-guard-small by Horizon Labs "
    "(https://huggingface.co/Horizon-Labs/prompt-injection-guard-small), Apache-2.0, "
    f"revision {REVISION[:8]}; backbone jhu-clsp/mmBERT-small, MIT. "
    "Converted to an INT8 VBRT container for the Vis C engine by the Vis project, "
    "published under the same terms."
)

MODEL_NOTICE = f"""Derived model notice: {ASSET_ID}

File: {MODEL_FILE}
Derived from {REPO}, revision {REVISION} (Apache-2.0; LICENSE.txt and NOTICE.txt sit next to
this file and are unmodified copies).

Changes made by the Vis project: every matrix is INT8 quantised, the two classifier logits are
folded into one, and the tokenizer is stored as the byte-level BPE blob the C engine reads. No
weight was retrained or fine-tuned.

The backbone of the source model is jhu-clsp/mmBERT-small (MIT License); its notice is reproduced
in NOTICE.txt. Based on {REPO}; Horizon Labs does not endorse or sponsor Vis.
"""


def check_destination(pack, names=STAGED + (MANIFEST_FILE,)):
    """Refuse a Vis home and refuse to overwrite anything a finished run left behind."""
    home = Path.home() / ".vis"
    if home == pack or home in pack.parents:
        raise SystemExit(
            f"{pack}: staging only, the destination must sit outside {home}; "
            "installing a pack into the Vis home is the gateway's job"
        )
    if not pack.exists():
        return
    if not pack.is_dir():
        raise SystemExit(f"{pack}: exists and is not a directory")
    taken = sorted(name for name in names if (pack / name).exists())
    if taken:
        raise SystemExit(f"{pack}: not replacing {', '.join(taken)}")


def verify_pin(name, actual, expected):
    """Stop on the first input that is not the pinned bytes."""
    if actual != expected:
        raise SystemExit(f"{name}: sha256 {actual} does not match the pin {expected}")
    return actual


def stage(directory, source):
    """Copy or download the pinned inputs, verifying each digest as it lands."""
    for name, expected in PINS.items():
        url = f"https://huggingface.co/{REPO}/resolve/{REVISION}/{name}"
        digest = hashlib.sha256()
        stream = (
            (source / name).open("rb")
            if source
            else urllib.request.urlopen(url, timeout=90)
        )
        with stream as src:
            with (directory / name).open("xb") as out:
                while chunk := src.read(1024 * 1024):
                    if out.tell() + len(chunk) > LIMIT:
                        raise SystemExit(f"{name}: exceeds the download limit")
                    digest.update(chunk)
                    out.write(chunk)
        verify_pin(name, digest.hexdigest(), expected)


def apache_ok(text):
    """Every Apache-2.0 marker has to appear, so a swapped or truncated licence stops here."""
    missing = [marker for marker in APACHE_MARKERS if marker not in text]
    if missing:
        raise SystemExit(f"LICENSE: not the Apache-2.0 text, missing {missing}")
    return True


def notice_ok(text):
    """The upstream NOTICE must name the model and reproduce the backbone MIT terms."""
    missing = [marker for marker in NOTICE_MARKERS if marker not in text]
    if missing:
        raise SystemExit(
            f"NOTICE: missing {missing}; the backbone attribution has to travel"
        )
    return True


def check_metadata(payload):
    """Refuse a repository that is gated, off the pin, or not Apache-2.0."""
    if payload.get("sha") != REVISION:
        raise SystemExit(
            f"{REPO}: metadata reports {payload.get('sha')}, not {REVISION}"
        )
    if payload.get("gated"):
        raise SystemExit(f"{REPO}: gated, extra terms would travel with the weights")
    licence = str((payload.get("cardData") or {}).get("license", ""))
    if licence.lower() not in ("apache-2.0", "apache 2.0"):
        raise SystemExit(
            f"{REPO}: metadata reports license {licence!r}, not Apache-2.0"
        )


def check_provenance(directory):
    """Run the licence gates on the verified copies, before the converter reads them."""
    apache_ok((directory / "LICENSE").read_text())
    notice_ok((directory / "NOTICE").read_text())


def read_header(path):
    """Version, tensor count and the 16 hparams of a VBRT file."""
    with path.open("rb") as f:
        head = f.read(12 + 4 * 16)
    if len(head) != 12 + 4 * 16 or head[:4] != b"VBRT":
        raise SystemExit(f"{path.name}: not a VBRT container")
    version, tensors = struct.unpack_from("<II", head, 4)
    return version, tensors, struct.unpack_from("<16I", head, 12)


def verify_model(path, accept_new):
    """Check size, digest and header: the pack must be the file the pin describes."""
    facts = read_header(path)
    if facts != HEADER:
        raise SystemExit(f"{path.name}: header {facts} is not the pinned {HEADER}")
    size = path.stat().st_size
    if size != MODEL_BYTES:
        raise SystemExit(f"{path.name}: {size} bytes, the pin has {MODEL_BYTES}")
    with path.open("rb") as f:
        digest = hashlib.file_digest(f, "sha256").hexdigest()
    if digest != MODEL_SHA256:
        if not accept_new:
            raise SystemExit(
                f"{path.name}: sha256 {digest} is not the pinned {MODEL_SHA256}; "
                "the converter or its inputs changed, pass --accept-new-sha to stage that"
            )
        print(f"warning: staging a new digest {digest}")
    return digest


def manifest_for(pack, digest):
    """Build the assets pack entry for a staged directory. The fragment never pins itself."""
    files = []
    for name in STAGED:
        data = (pack / name).read_bytes()
        files.append(
            {
                "path": name,
                "bytes": len(data),
                "sha256": hashlib.sha256(data).hexdigest(),
                "url": f"{RELEASE}/{RELEASE_NAMES[name]}",
            }
        )
    return [
        {
            "sources": [{"host": "pack", "kind": "files", "files": files}],
            "license": "Apache-2.0",
            "id": ASSET_ID,
            "is-redistributed": True,
            "engine": "injection-guard",
            "source-url": f"https://huggingface.co/{REPO}/tree/{REVISION}",
            "is-commercial-ok": True,
            "install-dir": ASSET_ID,
            "requires": list(STAGED),
            "attribution": ATTRIBUTION,
            "provenance": {
                "source-revision": REVISION,
                "weights-sha256": PINS["model.safetensors"],
                "converted-by": "crates/gateway/vis-inference-c/tools/horizon_small.py",
                "gateway-keys": {
                    "injection_guard": "model",
                    "injection_model_sha256": digest,
                },
            },
        }
    ]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("pack", type=Path, help="pack directory to create")
    parser.add_argument(
        "--source", type=Path, help="read pinned inputs here instead of downloading"
    )
    parser.add_argument(
        "--accept-new-sha",
        action="store_true",
        help="stage the digest this run produces instead of the pinned one",
    )
    args = parser.parse_args()
    if sys.version_info[:3] != (3, 14, 6):
        parser.error("use uv run -p 3.14.6 for the expected Unicode tables")
    check_destination(args.pack)
    args.pack.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=args.pack.parent) as temp:
        directory = Path(temp)
        stage(directory, args.source)
        if not args.source:
            with urllib.request.urlopen(
                f"https://huggingface.co/api/models/{REPO}", timeout=90
            ) as response:
                check_metadata(json.load(response))
        check_provenance(directory)
        output = directory / MODEL_FILE
        converter = Path(__file__).with_name("convert_modern.py")
        subprocess.run(
            [
                sys.executable,
                str(converter),
                str(directory),
                str(output),
                "--quant",
                "q8",
            ],
            check=True,
        )
        digest = verify_model(output, args.accept_new_sha)
        # The pack carries the upstream texts unchanged, under the names the manifest requires.
        for upstream, staged in (("LICENSE", "LICENSE.txt"), ("NOTICE", "NOTICE.txt")):
            (directory / staged).write_bytes((directory / upstream).read_bytes())
        (directory / NOTICE_FILE).write_text(MODEL_NOTICE)
        fragment = manifest_for(directory, digest)
        (directory / MANIFEST_FILE).write_text(json.dumps(fragment, indent=2) + "\n")
        # Publish the whole set or nothing: the manifest names files that are already in place.
        if not args.pack.exists():
            os.mkdir(args.pack)
        for name in STAGED + (MANIFEST_FILE,):
            os.link(directory / name, args.pack / name)
    print(f"Staged {args.pack} (not published, not installed):")
    for row in fragment[0]["sources"][0]["files"]:
        print(f"  {row['bytes']:>12} {row['sha256']} {row['path']}")
    print(f"  {'':>12} {'':64} {MANIFEST_FILE}")
    print(
        f"gateway reads it as models/injection.vbrt with injection_model_sha256: {digest}"
    )


if __name__ == "__main__":
    main()
