"""Run this script from the repo root, with -B and an optional review.json path.

Local gate on a disposable copy of HEAD. One guard and one exact Rust test
per trial. Use mutation_gate.py's revision-bound review format. These tests
exercise local decisions, not public admission, OS isolation or key custody.
"""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

from mutation_gate import gate, output, require


CRYPTO = ("vis-crypto", "--test delegation", "src/delegation.rs")
STORE = ("vis-store-sqlite", "--features authority --test authority", "src/authority.rs")
CORE = ("vis-gateway-core", "--lib", "src/extensions/capabilities.rs")
ARGS = (*CORE[:2], "src/extensions/capabilities/arguments.rs")
SERVER = ("vis-gateway-server", "--lib", "src/host/extensions/package/session/direct/approval.rs")
CAP = "extensions::capabilities::"
APPROVAL = "host::extensions::package::session::direct::tests::approval::"
LAYERS = APPROVAL + "every_layer_must_independently_cover_the_same_call"
DENIAL = "assertion failed: live(move |_, a| mutate(a.grants.get_mut(&layer).unwrap()), 10)().is_err()"
WIDER = "child_requires_the_exact_parent_and_only_delegable_pairs"
ISSUE = "assertion failed: wider.issue(&delegate, 20, Some(&parent)).is_err()"
TARGETS = {
    "identity-expiry": (CRYPTO, "now >= self.expires_at", "now > self.expires_at",
                        "reject_ambiguous_scopes_and_invalid_times", "assertion failed: root.verify(&wire, now, None).is_err()"),
    "identity-audience": (CRYPTO, "grant.audience.id() != self.gateway.id() || ", "",
                          "chain::one_person_can_delegate_independently_on_two_gateways",
                          "assertion failed: other.verify(&b, 10, &path).is_err()"),
    "ancestor-expiry": (CRYPTO, "&& self.expires_at <= parent.expires_at", "", WIDER, ISSUE),
    "ancestor-scope": (CRYPTO, "p.delegable && p.key() == right.key()", "p.delegable && p.action == right.action",
                       WIDER, ISSUE),
    "missing-proof": (STORE, "None => return Ok(None),", "None => continue,",
                      "fresh_gateway_proof_per_ancestor_not_an_online_phone", "assertion failed: !db.admits_remote("),
    "challenge-expiry": (STORE, "&& end.saturating_sub(start) <= WINDOW_MS", "",
                         "challenge_expires_on_logical_time", "expired logical challenge accepted"),
    "elapsed-expiry": (STORE, "&& timer.elapsed() <= Duration::from_millis(WINDOW_MS)", "",
                       "challenge_expires_even_if_logical_time_stalls", "expired monotonic challenge accepted"),
    "final-expiry": (STORE, "&& chain.covers(end, request, local)", "",
                     "rollback_cannot_revive_expired_grant", "assertion failed: !db.admits_remote("),
    "export-default-deny": (CORE, "!tool.exportable || ", "",
                            CAP + "tests::installation_and_delegation_cannot_make_a_tool_exportable",
                            "left: Some(LocalUnjailed)"),
    "fixed-override": (ARGS, "Argument::Fixed(_) => None,", "Argument::Fixed(_) => Some(()),",
                       CAP + "arguments::tests::rejects_overrides_aliases_duplicates_and_unknown_keys_at_every_level",
                       '{"mode":"read"}'),
    "caller-audience": (SERVER, "|| audience != authority.target", "",
                        APPROVAL + "cache_hits_require_the_exact_reviewed_binding",
                        "assertion failed: cache.queue(swapped).is_err()"),
    "grant-default-deny": (SERVER, "let grant = authority.grants.get(&layer).ok_or_else(denied)?;",
                           "let Some(grant) = authority.grants.get(&layer) else { continue };", LAYERS, "assertion `left == right` failed: mask 0"),
    "grant-scope": (SERVER, "|| grant.resource != authority.resource", "", LAYERS, DENIAL),
    "grant-expiry": (SERVER, "now_at >= grant.expires_at", "now_at > grant.expires_at", LAYERS, DENIAL),
    "consent-expiry": (SERVER, "current.now_at >= self.expires_at", "current.now_at > self.expires_at",
                       APPROVAL + "stale_prompt_expiry_and_clock_rollback_fail_closed",
                       "assertion failed: cache.queue(valid(time)).is_err()"),
}


def classify(result, test, evidence):
    lines = result.stdout.splitlines()
    require(sum(line.startswith("test result:") for line in lines) == 1,
            f"expected one test summary for {test}")
    if (result.returncode == 0 and f"test {test} ... ok" in lines
            and "test result: ok. 1 passed; 0 failed; 0 ignored;" in result.stdout):
        return "survived"
    panics = [i for i, line in enumerate(lines) if line.startswith(f"thread '{test}'") and "panicked at" in line]
    if (result.returncode == 101 and evidence and f"test {test} ... FAILED" in lines
            and "test result: FAILED. 0 passed; 1 failed; 0 ignored;" in result.stdout
            and len(panics) == 1):
        message = lines[panics[0] + 1:panics[0] + 3]
        if message and (message[0].startswith(evidence)
                        or (message[0].startswith("assertion `left == right` failed")
                            and len(message) == 2 and message[1].strip() == evidence)):
            return "killed"
    raise ValueError(f"unexpected result for {test}:\n{result.stdout[-1800:]}")


def trial(root, target, mutate):
    (package, flags, source), old, new, test, evidence = target
    group = "wire" if package == "vis-crypto" else "gateway"
    path = root / "crates" / group / package / source
    original = path.read_text()
    require(original.count(old) == 1 and old != new, f"expected one guard: {old}")
    command = ["cargo", "test", "--frozen", "--color", "never", "-p", package,
               *flags.split(), test, "--", "--exact", "--test-threads=1"]
    try:
        if mutate:
            path.write_text(original.replace(old, new))
        result = subprocess.run(command, cwd=root, timeout=600, capture_output=True, text=True,
                                env=dict(os.environ, CARGO_TARGET_DIR=str(root / "target")))
        if not result.stdout:
            raise ValueError(result.stderr[-1800:])
        return classify(result, test, evidence if mutate else None)
    finally:
        if mutate:
            path.write_text(original)


def main():
    require(len(sys.argv) <= 2, __doc__)
    # A caller such as a Git hook may have exported its own checkout and index.
    for key in list(os.environ):
        if key.startswith("GIT_"):
            del os.environ[key]
    revision = output("git", "rev-parse", "HEAD").strip()
    review = (json.loads(Path(sys.argv[1]).read_text()) if len(sys.argv) == 2
              else {"revision": revision, "decisions": []})
    outcomes = {}
    with tempfile.TemporaryDirectory(prefix="vis-guards-") as work:
        root = Path(work).resolve() / "vis"
        subprocess.run(["git", "clone", "--quiet", "--local", "--no-checkout", ".", root], check=True, timeout=90)
        require(Path(output("git", "-C", root, "rev-parse", "--show-toplevel").strip()).resolve() == root,
                "expected disposable checkout")
        require(Path(output("git", "-C", root, "rev-parse", "--absolute-git-dir").strip()).resolve() == root / ".git",
                "expected disposable Git directory")
        subprocess.run(["git", "checkout", "--quiet", "--detach", revision], cwd=root, check=True, timeout=90)
        require(output("git", "-C", root, "rev-parse", "HEAD").strip() == revision,
                "unexpected disposable revision")
        for name in ("guard_mutations.py", "mutation_gate.py"):
            committed = root / "tools" / "testenv" / name
            require(committed.is_file() and committed.read_bytes() == Path(__file__).with_name(name).read_bytes(),
                    f"run the committed {name}")
        version = output("rustc", "-V").strip()
        require(f'channel = "{version.split()[1]}"' in (root / "rust-toolchain.toml").read_text(),
                "use the pinned Rust toolchain")
        print(revision, version, flush=True)
        for name, target in TARGETS.items():
            require(trial(root, target, False) == "survived", "baseline failed")
            try:
                outcomes[name] = trial(root, target, True)
            except subprocess.TimeoutExpired:
                outcomes[name] = "timeout"
            print(name, "baseline passed,", outcomes[name], flush=True)
    gate(TARGETS, outcomes, revision, review)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, subprocess.SubprocessError) as error:
        sys.exit(str(error))
