#!/usr/bin/env python3
"""Report new uses of Clojure concurrency primitives under src/."""

import re
import subprocess
import sys
from collections import Counter


# Check code tokens, not comments, docstrings, regexes, keywords or local names
# such as agent-id. Keep the newline positions after removing strings.
TOKEN = re.compile(
    r';[^\n]*|"(?:[^"\\]|\\.)*"|\\(?:[^\s]|[^\s][^\s()\[\]{}]*)'
    r'|(?<=[\s(\[{}\'`@~^])'
    r'(?P<symbol>(?:java\.lang\.)?Thread\.|(?:java\.util\.concurrent\.)?Executors/[^\s()\[\]{}]+'
    r'|(?:clojure\.core/)?(?:future|pmap|agent))(?=$|[\s()\[\]{}])',
    re.DOTALL,
)


def git(*args):
    return subprocess.check_output(["git", *args])


def primitives(revision, path):
    paths = git("ls-tree", "-z", revision, "--", path)
    if not paths:
        return Counter()
    text = git("show", f"{revision}:{path}").decode("utf-8")
    return Counter(m["symbol"] for m in TOKEN.finditer("\n" + text) if m["symbol"])


def main(base, head):
    paths = git("diff", "--no-renames", "--name-only", "-z", base, head, "--", "src/")
    violations = False
    for raw_path in paths.split(b"\0"):
        if not raw_path.endswith((b".clj", b".cljc", b".cljs")):
            continue
        path = raw_path.decode("utf-8")
        added = primitives(head, path) - primitives(base, path)
        for symbol, count in sorted(added.items()):
            print(f"{path}: {count} new use(s) of {symbol}")
            violations = True
    return int(violations)


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit("Usage: python3 bin/check-thread-diff.py BASE HEAD")
    sys.exit(main(*sys.argv[1:]))
