"""Check that each pinned OpenAPI operation has a golden request or an exception."""
import argparse
from collections import defaultdict
from dataclasses import dataclass
import gzip
import hashlib
import json
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
SPEC = ROOT / "crates/core/vis-core/src/routes/openapi.gen.json.gz"
FIXTURES = ROOT / "tests/golden"
EXCEPTIONS = FIXTURES / "uncovered"
PROVENANCE = FIXTURES / "capture-provenance"
DOC = ROOT / "docs/GOLDEN.md"
START = "<!-- golden-coverage:start -->"
END = "<!-- golden-coverage:end -->"
METHODS = {"get", "post", "put", "patch", "delete", "head", "options", "trace"}
VARIABLE = re.compile(r"\{[^{}]+\}")


@dataclass(frozen=True)
class Operation:
    id: str
    method: str
    path: str

    def matcher(self):
        parts = self.path.split("/")
        if self.path == "/docs/{path}":
            return 0, re.compile(r"/docs/.+")
        literal = sum(not VARIABLE.fullmatch(part) for part in parts)
        regex = "/".join("[^/]+" if VARIABLE.fullmatch(part) else re.escape(part) for part in parts)
        return literal, re.compile(regex)


def operations(spec):
    seen = set()
    for path, item in sorted(spec["paths"].items()):
        for method, operation in sorted(item.items()):
            if method not in METHODS:
                continue
            name = operation["operationId"]
            if name in seen:
                raise ValueError(f"duplicate OpenAPI operation ID: {name}")
            seen.add(name)
            yield Operation(name, method.upper(), path)


class Inventory:
    def __init__(self, spec):
        self.operations = tuple(operations(spec))
        self.by_id = {operation.id: operation for operation in self.operations}
        self.by_method = defaultdict(list)
        self.hits = defaultdict(list)
        for operation in self.operations:
            rank, regex = operation.matcher()
            self.by_method[operation.method].append((rank, regex, operation))

    def match(self, method, path):
        path = path.split("?", 1)[0]
        found = [(rank, operation) for rank, regex, operation in self.by_method[method.upper()]
                 if regex.fullmatch(path)]
        if not found:
            return None
        rank = max(score for score, _ in found)
        best = [operation for score, operation in found if score == rank]
        if len(best) != 1:
            raise ValueError(f"ambiguous OpenAPI operation for {method} {path}")
        return best[0]

    def record(self, name, exchange):
        request = exchange.get("sent", exchange["request"])
        operation = self.match(request["method"], request["path"])
        if operation is not None:
            self.hits[operation.id].append((name, exchange["response"]["status"]))

    def missing(self):
        return [operation for operation in self.operations if operation.id not in self.hits]

    def outcomes(self, name):
        statuses = [status for _, status in self.hits.get(name, ())]
        return (any(status == 101 or 200 <= status < 300 for status in statuses),
                any(400 <= status < 500 for status in statuses))

    def paired(self, name):
        return all(self.outcomes(name))

    def validate(self, exceptions):
        for name, reason in exceptions.items():
            if name not in self.by_id:
                raise ValueError(f"unknown OpenAPI operation in {EXCEPTIONS.name}: {name}")
            if not isinstance(reason, str) or not reason.strip() or "\n" in reason or "|" in reason:
                raise ValueError(f"one plain line of reason is required for {name}")
            if self.paired(name):
                raise ValueError(f"remove exception for {name}: both outcomes are recorded")
        unlisted = [op.id for op in self.missing() if op.id not in exceptions]
        if unlisted:
            raise ValueError("add recordings or reasons for: " + ", ".join(unlisted))


def verified_capture(path, pin, provenance):
    raw = path.read_bytes()
    fixture = json.loads(raw)
    commit = fixture.get("engine", {}).get("commit")
    if commit != pin:
        approved = (provenance.get("pin") == pin
                    and provenance.get("recorded_at") == commit
                    and provenance.get("sha256", {}).get(path.name) == hashlib.sha256(raw).hexdigest())
        if not approved:
            raise ValueError(f"{path.name} does not name the recording pin of capture-provenance")
    return fixture


def inventory():
    with gzip.open(SPEC, "rt", encoding="utf-8") as source:
        data = Inventory(json.load(source))
    provenance = json.loads(PROVENANCE.read_bytes()) if PROVENANCE.is_file() else {}
    pin = provenance.get("pin")
    commits = set()
    for path in sorted(FIXTURES.glob("*.json")):
        fixture = verified_capture(path, pin, provenance) if pin else json.loads(path.read_text(encoding="utf-8"))
        if not pin:
            # One recording set: each capture names the same recording commit.
            commits.add(fixture.get("engine", {}).get("commit"))
            if len(commits) != 1:
                raise ValueError(f"{path.name} names a different recording commit")
        for exchange in fixture["exchanges"]:
            data.record(path.stem, exchange)
    return data


def render(data, exceptions):
    missing = data.missing()
    paired = sum(data.paired(op.id) for op in data.operations)
    lines = [START, "Generated by `bin/golden coverage --write`. Do not edit this block.", "",
             f"**{len(missing)} of {len(data.operations)} operations have no recorded request.**",
             f"{paired} operations have both a success and a client refusal.", "",
             "| Operation ID | Method | Path | Recorded outcomes | Exception |",
             "| --- | --- | --- | --- | --- |"]
    outcomes = {
        (True, True): "Success and refusal", (True, False): "Success only",
        (False, True): "Refusal only", (False, False): "Request only",
    }
    for op in data.operations:
        state = outcomes[data.outcomes(op.id)] if op.id in data.hits else "No request"
        reason = exceptions.get(op.id, "—")
        lines.append(f"| `{op.id}` | {op.method} | `{op.path}` | {state} | {reason} |")
    return "\n".join([*lines, END])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--write", action="store_true", help="update the generated table")
    args = parser.parse_args()
    try:
        data = inventory()
        exceptions = json.loads(EXCEPTIONS.read_text())
        data.validate(exceptions)
        previous = DOC.read_text()
        if previous.count(START) != 1 or previous.count(END) != 1:
            raise ValueError(f"coverage markers must occur once in {DOC.name}")
        head, block = previous.split(START)
        _, tail = block.split(END)
        updated = head + render(data, exceptions) + tail
        if updated != previous:
            if not args.write:
                raise ValueError("the coverage table is stale; run bin/golden coverage --write")
            DOC.write_text(updated)
        print(f"OpenAPI coverage: {len(data.operations) - len(data.missing())}/{len(data.operations)} operations recorded")
    except (OSError, KeyError, ValueError) as error:
        sys.exit(f"golden coverage: {error}")


if __name__ == "__main__":
    main()
