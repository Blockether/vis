"""Find the staged manual. Neither binary embeds it."""
from pathlib import Path
import subprocess

ROOT = Path(__file__).resolve().parents[2]
MANUAL_SETS = {"runtime-manuals", "runtime-manual-search"}


def manual_id():
    return subprocess.check_output([ROOT / "tools/release/manual-id"], text=True).strip()


def staged_manual():
    source = manual_id()
    root = ROOT / "target/manual" / source
    stamp = root / "SOURCE"
    if (root / "index.html").is_file() and stamp.is_file() and stamp.read_text().strip() == source:
        return root
    return None
