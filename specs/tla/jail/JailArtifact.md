# JailArtifact

**Today: finding.** Another Vis process can remove a runtime tree after a
caller selects it. **PROPOSAL: pass at these bounds.** Activation at process
start and a claim that shares the store lock with GC prevent this schedule.

## Today: bundled acquisition

| Step | Code |
|---|---|
| Resolve, or take the JVM lock and resolve again | `python/runtime.clj:73–77,137,164–187` |
| Download and unpack into a private staging directory | `python/runtime.clj:85–135,187–198` |
| Move the directory, then check the library file even if the move failed | `python/runtime.clj:107–123,199–203` |
| Try to claim the selected store tree; return the path even if the claim fails | `python/runtime.clj:139–173`; `paths.clj:488–506` |
| Keep the current binary's pin and the newest install; check claim or age before delete | `foundation/housekeeping.clj:315–369,371–410,694–716` |
| Use the jail beside the selected Python library for a managed spawn | `sandbox/jail.clj:677–714`; runtime `Jail.java:66–89,185–196,250–285` |

**Finding A (`ReturnHasLibrary`):** start an older Vis process and a newer Vis
process with the same store. Let the older process's pinned tree be an aged,
unclaimed numeric version, not the newer process's pin or the newest installed
version. Run these steps before the older process loads the library:

1. The old process resolves the existing library path (`python/runtime.clj:172`).
2. The new process judges that the tree can be reclaimed
   (`foundation/housekeeping.clj:378–385,407–410,707–709`).
3. The new process deletes the tree (`foundation/housekeeping.clj:387–400`).
4. The old process skips the claim because the directory no longer exists,
   or cannot open the claim file (`python/runtime.clj:159–161`;
   `paths.clj:495–506`).
5. The old process returns the selected path without another existence check
   (`python/runtime.clj:162`).

**Finding B (`OldClaimKept`, `ClaimedReturnHasLibrary`):** the old process
resolves; the new process judges it reclaimable; the old process takes the
claim successfully; the new process deletes on the prior judgement, **before**
the old process returns. It returns the deleted path even after a successful
claim. The sweep passes `nil` as `lock-root`
(`foundation/housekeeping.clj:709`). The no-root form protects only one JVM
(`paths.clj:464–474`), and the runtime claim does not take this lock. The sweep
does not check the claim again between the judgement and deletion. The shared
file lock is a signal, not protection against unlink on Unix.

These are acquisition and availability failures, not evidence of an unconfined
spawn. The traces were checked against the source, not run on a live store.
The baseline checks the runtime file, not jail conformance. The current loader
links required symbols once but resolves optional symbols separately
(runtime `Jail.java:66–89,333–345`). There is no passing-receipt gate today.
On Linux the startup signal-scope check can warn and continue
(`gateway/server.clj:2934–2938`).

## PROPOSAL: standalone artifact

- Stage bytes outside the live store. Verify their digest against the expected
  digest before publish. Publish a complete, immutable tree. Reject bad bytes
  or lose staging without changing the selected tree.
- Store a passing receipt for exactly `(digest, platform, PolicyProfile)`.
  A different digest, platform, or profile does not satisfy an enabled policy.
- Selection and rollback change the next-start pointer and its backup, not any
  live process. Prepare a pointer change under the store lock. Commit both
  values or abort without a change. The start of a new gateway takes a
  provisional store claim before native loading. Load failure drops the claim
  and leaves no process pin. Load success transfers the claim to one
  `JailGeneration`. Required and optional symbols and all native handles use
  that same generation. A gateway can bind the library without a receipt;
  it cannot use it for an enabled policy without the exact passing receipt.
- Reject an unknown input key before it can reach the provider. For known
  fields, reject those outside the selected profile. The model checks these
  two guards independently.
- An enabled request can fail because no provider is bound, the provider load
  failed, or native spawn failed. Record that failure for the current request,
  then refuse it. A transition that tries an unconfined retry after one of
  these failures is not permitted. An explicitly disabled policy can use the
  native lifecycle path. It is not a fallback. The model checks the refusal,
  not its error text.
- Keep the selected digest, the rollback digest, and any digest claimed by a
  live process or load in progress. Pointer changes, start-time claim, and GC
  use one cross-process store lock. GC holds the lock from selection of its
  target through removal. Acquire the provisional claim in the same step as
  the selection read. Native loading runs outside the store lock, with the
  claim held. GC can run after the last claim ends; it does not depend on age.
- Clean up old resources using the new generation and the old `OwnerRecord`.
  A failed or interrupted sweep leaves the record. An old artifact does not
  have to stay installed for a later sweep.

## Bounds and assumptions

- Baseline: two cold callers in one JVM, one other publisher that can win the
  move, one old reader, one independent sweep, one pinned new tree and one
  eligible old tree. The sweep cannot reclaim the new tree in this fixture.
  The private staging payload either has the expected file or does not. No
  live installer, Python environment, or native launch was run.
- Proposal: two digests, two process incarnations, one owner record, one
  pending selection with one rollback slot, one staged candidate, and one
  current launch request at a time. A request has one input key. A sentinel
  stands for any unknown key; this is not a wire parser or a multi-key test.
  A run uses one platform and profile. Four initial pairs: Linux live,
  Linux live with signal scope, macOS live, and Windows copy-in. The model can
  have a receipt for any of the four pairs. It allows one symbolic digest to
  occur in more than one pair so the tuple checks are not vacuous.
- Receipt authenticity and correct probes are inputs to this model. It does
  not prove ABI, OS confinement, signature trust, receipt revocation, or how
  to bind a receipt to a probe suite version.
- Implementation obligations: publish the verified tree atomically; commit
  the selection and rollback pair atomically; use the same OS store lock in
  all claim and GC clients; transfer the provisional claim to the live pin
  without releasing it. The model splits lock acquisition, commit, and abort,
  but does not prove OS lock semantics or durability after power loss.
  A crash before commit leaves the old pair. A load failure leaves no pin.
  Native spawn failure and a request without a provider both refuse.
- This model checks top-level enabled policy. Inherited confinement and
  which callers request disabled policy are separate decisions. It does not
  use an environment flag as proof of confinement. Windows copy-in does not
  claim live-path or signal-scope support. Linux without a signal-scope
  receipt cannot satisfy a request for signal scope; other profiles need
  their own receipts.
- `JailOwnerReap` owns PID plus start-time checks and cleanup semantics. The
  proposal assumes the new provider can clean resources made by the old one
  with the stable owner record (`sandbox/jail.clj:244–280,299–315`). Check this
  compatibility with native probes on each platform. `ShellPtyHandles`,
  `McpStdio`, `WorkerLifecycle` and `JailEgress` own handle and policy use.
- Safety only. Stutter is allowed, including after failure. There is no claim
  that an install, restart, sweep, or GC must finish. There is no fairness.

## EveryState checks

Counts are distinct / generated states; a failed check stops at the witness.
Times are checker times from one local run, in milliseconds.

| Configuration | Verdict | States | ms |
|---|---|---:|---:|
| `JailArtifact.cfg` | FAIL `ReturnHasLibrary`, 5 steps | 338 / 902 | 8.3 |
| Baseline, `NEXT ColdNext` | PASS, exhaustive | 186 / 609 | 11.1 |
| Baseline, replace `ReturnHasLibrary` with `OldClaimKept` | FAIL `OldClaimKept`, 4 steps | 162 / 379 | 12.2 |
| Baseline, replace `ReturnHasLibrary` with `ClaimedReturnHasLibrary` | FAIL `ClaimedReturnHasLibrary`, 5 steps | 340 / 912 | 7.3 |
| `JailArtifact.adversarial.cfg` | PASS, exhaustive, depth 24 | 180,576 / 2,641,325 | 789.7 |

Nine finite model traces conform: cross-version cleanup after GC; rollback
before restart; Windows copy-in refusal then launch with the exact receipt;
refusal with no provider; refusal after a failed load; refusal after a failed
native spawn; refusal of an unknown input key; an explicitly disabled launch;
and abort of a prepared pointer change followed by load of the old selection.
Two invalid traces do not conform: get a provisional claim while GC holds the
lock, and start GC of a previous selection while its provisional claim is still
live. These are checks of the model, not product runs.

Each mutant keeps all steps and adds one incorrect action variant. The
`TornPointer` variant omits the backup write; the others remove one guard.
No mutant fails on deadlock, setup, or evaluation.

| Mutant suffix | Intended invariant (all FAIL) | Steps | States | ms |
|---|---|---:|---:|---:|
| `NoJvmLock` | `OneProvisioner` | 4 | 37 / 77 | 1.2 |
| `NoFinalFile` | `ColdReturnHasLibrary` | 7 | 126 / 318 | 1.4 |
| `NoDigest` | `DigestVerified` | 2 | 54 / 135 | 1.4 |
| `NoRestart` | `OneJailGeneration` | 9 | 17,422 / 182,355 | 281.1 |
| `NoReceipt` | `ReceiptOnLaunch` | 8 | 8,528 / 87,732 | 148.9 |
| `WrongDigest` | `ReceiptOnLaunch` | 8 | 8,528 / 88,502 | 157.1 |
| `WrongPlatform` | `ReceiptOnLaunch` | 9 | 15,032 / 165,327 | 287.6 |
| `WrongProfile` | `ReceiptOnLaunch` | 9 | 14,670 / 160,455 | 291.5 |
| `UnknownField` | `RefuseUnknownKey` | 1 | 15 / 33 | 1.2 |
| `UnsupportedField` | `RefuseUnsupported` | 1 | 15 / 33 | 1.1 |
| `Fallback` (no provider) | `NoUnconfinedFallback` | 2 | 81 / 322 | 1.7 |
| `FallbackLoad` | `NoUnconfinedFallback` | 4 | 671 / 5,056 | 8.4 |
| `FallbackNative` | `NoUnconfinedFallback` | 2 | 79 / 264 | 1.7 |
| `TornPointer` | `PointerPairCommitted` | 5 | 1,269 / 10,829 | 17.4 |
| `CollectSelected` | `SelectedKept` | 3 | 282 / 1,572 | 4.1 |
| `CollectRollback` | `RollbackKept` | 8 | 8,565 / 83,437 | 144.8 |
| `CollectClaimed` | `ClaimedKept` | 8 | 8,525 / 83,131 | 140.4 |
| `EarlyForget` | `OwnerRecordKept` | 4 | 656 / 4,821 | 8.2 |

To check the two files from the EveryState directory:

```sh
PYTHONPATH=src .venv/bin/python - <<'PY'
from pathlib import Path
import vis_everystate as t

m = Path.home() / "vis/specs/tla/jail/JailArtifact.tla"
base = m.with_suffix(".cfg")
for cfg in (base, m.with_suffix(".adversarial.cfg")):
    print(t.check(m, config=cfg).headline)
text = base.read_text()
print(t.check(m, config=text.replace("NEXT BaselineNext", "NEXT ColdNext")).headline)
for name in ("OldClaimKept", "ClaimedReturnHasLibrary"):
    print(t.check(m, config=text.replace("INVARIANT ReturnHasLibrary", f"INVARIANT {name}")).headline)
PY
```

The Vis wrapper does not expose a module search path. To check mutants that
extend the main module, use the same checker with the parent module directory:

```sh
PYTHONPATH=src .venv/bin/python - <<'PY'
from pathlib import Path
import everystate as e

root = Path.home() / "vis/specs/tla/jail"
for m in sorted((root / "mutants").glob("JailArtifact_*.tla")):
    r = e.check(m, module_dirs=[root], workers=1)
    print(m.stem, r.status, r.property, r.distinct, r.generated, r.duration_ms)
PY
```
