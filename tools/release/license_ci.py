"""Join GitHub Actions license checks for one pushed tree, not release approvals.

The full Git tree covers tools, lockfiles, generators, policies and vendored
inputs without a path allowlist. Use only direct job outputs from this run;
rerun all jobs after a cancellation. A release still needs an independent
review of its actual archives, versions and use, not these fixture results.
"""

import json
import os
import re
import subprocess
import sys
from pathlib import Path

CHECKS = {
    "check": ("generated", "packer"),
    "deps": ("cargo_policy", "cargo_fixtures"),
    "companion": ("use_fixtures", "web_assets"),
    "license-tests": ("inventory", "notices", "binding"),
}
INVARIANTS = {
    "INV-LIC-001": ("cargo_policy", "web_assets", "inventory"),
    "INV-LIC-002": ("cargo_policy", "cargo_fixtures", "use_fixtures"),
    "INV-LIC-003": ("cargo_fixtures", "inventory", "packer"),
    "INV-LIC-004": ("use_fixtures", "binding"),
    "INV-LIC-005": ("generated", "web_assets", "notices"),
    "INV-LIC-006": ("binding", "inventory"),
    "INV-LIC-007": ("binding",),
    "INV-LIC-008": ("notices", "packer", "web_assets"),
}


def context(root, sha, run, attempt):
    head, tree = subprocess.check_output(
        ["git", "rev-parse", "HEAD", "HEAD^{tree}"], cwd=root, text=True
    ).splitlines()
    if head != sha or not all(re.fullmatch(r"[1-9][0-9]*", n) for n in (run, attempt)):
        raise ValueError("Wrong checkout or missing CI run identity")
    if subprocess.run(["git", "diff", "--quiet", "HEAD", "--"], cwd=root).returncode:
        raise ValueError("Tracked inputs changed during verification")
    return {"sha": sha, "tree": tree, "run": run, "attempt": attempt}


def receipt(identity, job, outcomes):
    if job not in CHECKS or outcomes != dict.fromkeys(CHECKS[job], "success"):
        raise ValueError(f"Missing or unsuccessful license checks in {job}")
    return {"context": identity, "job": job, "checks": outcomes}


def verify(identity, jobs):
    if set(jobs) != set(CHECKS):
        raise ValueError("Unexpected or missing license jobs")
    results = {}
    for job, checks in CHECKS.items():
        item = jobs[job]
        if item.get("result") != "success":
            raise ValueError(f"Unsuccessful job: {job}")
        record = json.loads(item.get("outputs", {}).get("license", "null"))
        if record != receipt(identity, job, dict.fromkeys(checks, "success")):
            raise ValueError(f"Missing or stale license evidence: {job}")
        results.update(record["checks"])
    if set(results) != {name for checks in INVARIANTS.values() for name in checks}:
        raise ValueError("Unmapped license checks")
    return {"context": identity, "invariants": INVARIANTS, "checks": results}


def main():
    env = os.environ
    identity = context(
        Path.cwd(), env["GITHUB_SHA"], env["GITHUB_RUN_ID"], env["GITHUB_RUN_ATTEMPT"]
    )
    if sys.argv[1] == "record":
        job = env["GITHUB_JOB"]
        outcomes = {key: env.get(key.upper()) for key in CHECKS[job]}
        record = receipt(identity, job, outcomes)
        with open(env["GITHUB_OUTPUT"], "a", encoding="utf-8") as output:
            print("license=" + json.dumps(record), file=output)
    elif sys.argv[1] == "verify":
        report = verify(identity, json.loads(env["LICENSE_JOBS"]))
        with open(env["GITHUB_STEP_SUMMARY"], "a", encoding="utf-8") as summary:
            print("### License checks (not distribution approval)", file=summary)
            print(
                "```json", json.dumps(report, indent=2), "```", sep="\n", file=summary
            )
    else:
        raise ValueError("Expected record or verify")


if __name__ == "__main__":
    main()
