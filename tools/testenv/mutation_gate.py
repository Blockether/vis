"""Run from the Vis root: python3 tools/testenv/mutation_gate.py [review.json]

Test the committed policy on Unix, not the launcher or kernel. Each target
names a denial and the assertion that must fail when that denial is removed.
No score. A survivor needs a stronger regression; a timeout needs a bounded
rerun. Both block even with a reason. Only a reviewed proof that a survivor
cannot change observable behavior can replace a kill. Never waive a timeout.

Example separate review record (reviewer identity and evidence are checked
in code review, not authenticated here):
{"revision":"<full commit>","decisions":[{"target":"scratch-inside-runtime",
 "disposition":"strengthen-test","reason":"Missing nested path case"}]}
Use rerun for timeouts. For equivalent include reviewer and evidence too.
"""
from concurrent.futures import ThreadPoolExecutor
import json
from pathlib import Path
import subprocess
import sys
import tempfile


ROOT = "crates/gateway/vis-policy/"
TEST = "isolated_worker_profile_grants_only_approved_boot_and_scratch"
# INV-CAP-001 / INV-CAP-004: only the worker profile boundary is exercised.
TARGETS = {
    "scratch-inside-runtime": ("|| path_starts_with(scratch, runtime_root)", "", "&paths, &paths, root"),
    "runtime-inside-scratch": ("|| path_starts_with(runtime_root, scratch)", "", "&paths, &paths, root"),
    "substituted-run-directory": ("manifest.run_directory != host.run_directory\n            || ", "",
                                  "&other, &host, root"),
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def gate(targets, outcomes, revision, review):
    require(targets and outcomes.keys() == targets.keys(), "missing or unexpected mutation results")
    require(review["revision"] == revision, "review belongs to another revision")
    require(isinstance(review["decisions"], list), "expected a list of decisions")
    decisions = {}
    for row in review["decisions"]:
        target = row["target"]
        require(target in targets and target not in decisions, f"unexpected or duplicate review: {target}")
        decisions[target] = row
    blocked = []
    for target, outcome in outcomes.items():
        row = decisions.get(target, {})
        if outcome == "killed" and not row:
            continue
        if outcome not in ("survived", "timeout"):
            blocked.append(f"{target}: {outcome}, check test run and review")
            continue
        action = row.get("disposition")
        needed = "rerun" if outcome == "timeout" else "strengthen-test"
        fields = ["reason"]
        if outcome == "survived" and action == "equivalent":
            fields += ["reviewer", "evidence"]
        elif action != needed:
            blocked.append(f"{target}: {outcome}, expected {needed} and reason")
            continue
        if not all(isinstance(row.get(k), str) and row[k].strip() for k in fields):
            blocked.append(f"{target}: missing {', '.join(fields)}")
        elif action == needed:
            blocked.append(f"{target}: {needed}: {row['reason']}")
    require(not blocked, "\n".join(blocked))


def classify(result, assertion):
    log = result.stdout + result.stderr
    if (result.returncode == 0 and "5 passed; 0 failed; 0 ignored" in log
            and TEST + " ... ok" in log):
        return "survived"
    if (assertion and result.returncode == 101 and "4 passed; 1 failed; 0 ignored" in log
            and TEST + " ... FAILED" in log
            and f"assertion failed: Profile::for_isolated_worker({assertion}).is_err()" in log):
        return "killed"
    raise ValueError(f"unexpected test result:\n{log}")


def run(sources, regex, mutation=None):
    with tempfile.TemporaryDirectory(prefix="vis-policy-") as work:
        assertion = None
        for path, text in sources.items():
            if path == "src/lib.rs" and mutation:
                old, new, assertion = mutation
                require(text.count(old) == 1, f"expected one guard: {old}")
                text = text.replace(old, new)
            dest = Path(work) / path
            dest.parent.mkdir(exist_ok=True)
            dest.write_text(text)
        compiler = ["rustc", "--edition=2024", "-L", f"dependency={regex.parent}"]
        # Compile and link separately. Build failures never count as kills.
        subprocess.run(compiler + ["--crate-name", "vis_policy", "--crate-type=rlib", "src/lib.rs",
                                   "--extern", f"regex_lite={regex}"], cwd=work, timeout=30, check=True)
        subprocess.run(compiler + ["--test", "tests/policy.rs", "-o", "policy_test", "--extern",
                                   "vis_policy=libvis_policy.rlib"], cwd=work, timeout=30, check=True)
        result = subprocess.run(["./policy_test", "--test-threads=1"], cwd=work, timeout=20,
                                capture_output=True, text=True)
        return classify(result, assertion)


def output(*args):
    return subprocess.check_output(args, timeout=60, text=True)


def main():
    require(len(sys.argv) <= 2, __doc__)
    revision = output("git", "rev-parse", "HEAD").strip()
    review = (json.loads(Path(sys.argv[1]).read_text()) if len(sys.argv) == 2
              else {"revision": revision, "decisions": []})
    version = output("rustc", "-V").strip()
    print(revision, version)
    pin = Path("rust-toolchain.toml").read_text()
    require(f'channel = "{version.split()[1]}"' in pin, "use the pinned Rust toolchain")
    subprocess.run(["git", "diff", "--quiet", revision, "--", ROOT, "Cargo.lock", "Cargo.toml",
                    "rust-toolchain.toml", __file__], check=True)
    records = output("cargo", "build", "--frozen", "-p", "regex-lite", "--message-format=json")
    regex, = [Path(f) for record in map(json.loads, records.splitlines())
              if record.get("target", {}).get("name") == "regex_lite"
              for f in record["filenames"] if f.endswith(".rlib")]
    sources = {path: output("git", "show", f"{revision}:{ROOT}{path}")
               for path in ("src/lib.rs", "src/network.rs", "src/paths.rs", "src/rules.rs", "tests/policy.rs")}
    require(run(sources, regex) == "survived", "baseline failed")
    print("baseline passed:", TEST)
    outcomes = {}
    with ThreadPoolExecutor(max_workers=3) as pool:
        jobs = {name: pool.submit(run, sources, regex, mutation) for name, mutation in TARGETS.items()}
        for name, job in jobs.items():
            try:
                outcomes[name] = job.result()
            except subprocess.TimeoutExpired:
                outcomes[name] = "timeout"
            print(name, outcomes[name])
    require(output("git", "rev-parse", "HEAD").strip() == revision, "revision changed; rerun")
    gate(TARGETS, outcomes, revision, review)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, subprocess.SubprocessError) as error:
        sys.exit(str(error))
