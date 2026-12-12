"""Stage optional checked model packs for the browser and native model tests."""
import argparse
import json
from pathlib import Path
import runpy


ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / "target/cover-assets"
MANIFESTS = ROOT / "crates/inference/vis-inference"
SPEECH_PACKS = {
    "batch": ("parakeet-tdt-0.6b-v3-int8", "piper-en_US-kristin-medium"),
    "live": ("vibevoice-asr-streaming-1.5b-int8", "pocket-tts-int8", "pocket-voice-clips"),
}
PROFILES = (*SPEECH_PACKS, "decisions", "decision-register")


def decision_upload_spec():
    model, = (row for row in json.loads((MANIFESTS / "decisions-manifest.json").read_text())
              if row["id"] == "gliner2.5-small")
    return model["artifacts"]["inference"]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("profile", choices=PROFILES)
    parser.add_argument("--offline", action="store_true")
    args = parser.parse_args()
    voice = runpy.run_path(str(ROOT / "tools/testenv/model_packs.py"))
    if args.profile == "decisions":
        voice["stage_laya"](CACHE, args.offline)
    elif args.profile == "decision-register":
        downloads = CACHE / "downloads"
        downloads.mkdir(parents=True, exist_ok=True)
        voice["download"](downloads, decision_upload_spec(), args.offline)
    else:
        voice["stage"](CACHE, SPEECH_PACKS[args.profile], args.offline)
    print(f"Staged {args.profile} model packs in {CACHE}")


if __name__ == "__main__":
    main()
