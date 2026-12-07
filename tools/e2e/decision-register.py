"""Check a local decision archive upload and alias activation."""

import argparse
import hashlib
import json
from pathlib import Path
import tempfile
import urllib.error
import urllib.request

from voice import LIVE, ROOT, data

ARCHIVE_SHA = "2dadae0d021fd6bbc16e2529f1798233853a7fb0be65a9a2f60b5b57ea18a790"
REVISION = "7132dc4561c3f94563c6147e75ffa8ef34c4964a"


def upload(host, body, length, sha, status):
    token = (host.home / "gateway.token").read_text().strip()
    req = urllib.request.Request(host.url + "/v1/decisions/models", data=body, headers={
        "Authorization": f"Bearer {token}", "Content-Type": "application/zip",
        "Content-Length": str(length), "X-Content-SHA256": sha, "X-Vis-Protocol": "23",
        "X-Vis-Min-Gateway-Protocol": "22",
    })
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    try:
        reply = opener.open(req, timeout=90)
    except urllib.error.HTTPError as error:
        reply = error
    with reply:
        row = json.load(reply)
        assert reply.code == status, (reply.code, row)
        return row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=ROOT / "target/release/vis")
    parser.add_argument("--sidecars", type=Path, required=True)
    parser.add_argument("--archive", type=Path, required=True, help="Pinned GLiNER fp32 ZIP")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.archive = args.archive.resolve(strict=True)
    args.config, args.text_only = "{}\n", True
    libs = args.sidecars.resolve(strict=True)
    with args.archive.open("rb") as archive:
        assert hashlib.file_digest(archive, "sha256").hexdigest() == ARCHIVE_SHA
    with tempfile.TemporaryDirectory(prefix="vg-decision-register-") as temp:
        root = Path(temp)
        models = root / "models"
        env = {"VIS_DECISION_MODELS_DIR": str(models), "VIS_INFERENCE_LIB_DIR": str(libs)}
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as host:
            bad = b"not an archive"
            unchecked = upload(host, bad, len(bad), "0" * 64, 400)
            assert unchecked["error"]["reason"] == "archive-checksum", unchecked
            invalid = upload(host, bad, len(bad), hashlib.sha256(bad).hexdigest(), 400)
            assert invalid["error"]["reason"] == "invalid-archive", invalid
            assert not list((models / "registered").iterdir())
            with args.archive.open("rb") as archive:
                row = upload(host, archive, args.archive.stat().st_size, ARCHIVE_SHA, 201)
            ref = f"sha256-{ARCHIVE_SHA}"
            assert row == {"installed": True, "model_ref": ref, "revision": REVISION}, row
            alias = "/v1/decisions/aliases/golden"
            assert data(host, alias, {"model_ref": ref}, method="PUT")["model_ref"] == ref
            assert data(host, alias) == {"alias": "golden", "model_ref": ref}
            assert not list((models / "registered").glob(".upload-*"))
    print("Decision register: digest, invalid ZIP, checked upload and alias passed.")


if __name__ == "__main__":
    main()
