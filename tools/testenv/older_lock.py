"""Print the runtime lock with the previous pin of one runtime repository.

The check of an approval across a runtime version needs an older release of
the runtime. This reads the Git history of the lock and prints the newest
earlier lock in which the pin of the repository differs. The checkout must
have enough history: for example, run `git fetch --deepen=500` first.
"""

import argparse
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LOCK = "contract/engine/runtimes.lock"


def git(*args):
    return subprocess.run(["git", "-C", str(ROOT), *args], check=True, capture_output=True, text=True).stdout


def pin(text, repository):
    for line in text.splitlines():
        words = line.split()
        if len(words) == 2 and words[0].rstrip("/").endswith("/" + repository):
            return words[1]
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repository", required=True, help="The repository name in the lock.")
    args = parser.parse_args()
    current = pin((ROOT / LOCK).read_text(), args.repository)
    if current is None:
        sys.exit(f"{LOCK} has no pin for {args.repository}.")
    for commit in git("log", "--format=%H", "--", LOCK).split():
        try:
            text = git("show", f"{commit}^:{LOCK}")
        except subprocess.CalledProcessError:
            continue
        older = pin(text, args.repository)
        if older and older != current:
            sys.stdout.write(text)
            return
    sys.exit(f"The Git history has no older pin for {args.repository}. Fetch more history.")


if __name__ == "__main__":
    main()
