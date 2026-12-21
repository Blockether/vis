"""Stage optional checked speech packs for the browser and native model tests."""
import argparse
from pathlib import Path
import runpy


ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / "target/cover-assets"
SPEECH_PACKS = {
    "batch": ("gigaam-multilingual-v2-q8", "zonos3-mini"),
    "live": ("gigaam-multilingual-v2-q8", "fireredvad-stream-q8", "zonos3-mini"),
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("profile", choices=SPEECH_PACKS)
    parser.add_argument("--offline", action="store_true")
    args = parser.parse_args()
    voice = runpy.run_path(str(ROOT / "tools/testenv/model_packs.py"))
    voice["stage"](CACHE, SPEECH_PACKS[args.profile], args.offline)
    print(f"Staged {args.profile} model packs in {CACHE}")


if __name__ == "__main__":
    main()
