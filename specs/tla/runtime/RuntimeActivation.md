# RuntimeActivation

**Baseline fails.** A native update can leave mixed files. Python cache cleanup
can remove a live claim's tree or let acquisition return a missing path.
**PROPOSAL passes** in the artifact store and release tuple checks. All eleven
mutants fail as intended.

## Baseline and code map

Paths starting with `python/`, `foundation/`, or `paths.clj` are relative to
`src/com/blockether/vis/internal/`.

- `StageBundle`: `bin/vis-agent:1231-1263` checks and unpacks the new release.
- `MoveEngine`, `MoveStamp`, `RemoveSidecar`, `MoveSidecar`, `MoveLauncher`:
  `bin/vis-agent:1280-1281,1291-1292,1305` replaces each part separately.
  `StopUpdate` is an interruption with no rollback. The EXIT trap at `:1217`
  removes temporary inputs, not files that already replaced the old ones.
- `ResolvePython`, `ClaimPython`, `ReturnPython`: `python/runtime.clj:73-77,
  152-173` resolves the cached path, makes a best-effort claim, and returns it.
  `paths.clj:488-506` does not report a failed claim to the caller. The cold
  acquisition path is separate: `python/runtime.clj:107-123,137-203` unpacks to
  staging, moves the directory, and checks for the library file. It does not
  join the shell release transaction.
- `JudgePython`, `RemovePython`: `foundation/housekeeping.clj:371-410,694-716`
  checks an eligible cache tree under the JVM lock only. `paths.clj:508-525`
  reports no claim when the claim file is missing, or releases its exclusive
  file lock before it reports a free claim. Another process can claim before
  deletion. The tree in this test is old enough for cleanup and is neither
  the sweeper's configured pin nor its newest version.

## Findings

1. `BundleSurvivesInterrupt`: stage the new release → move the engine → stop
   the updater. The engine is new; the stamp, Python sidecar and wrapper are
   old. `bin/vis-agent:1280-1281,1291-1292,1305` has no commit that covers these
   files together. A stop after `:1291` can also leave no sidecar. The model
   does not assert that every mixed pair fails to boot.
2. `CacheKeepsClaims`: resolve the old Python path → a different process
   judges the tree free → the reader takes a shared claim → the sweeper removes
   the tree. The judgement and deletion do not share a cross-process store
   lock with the reader. This path applies where the filesystem permits
   unlinking an open file, such as Unix. This also appears in `JailArtifact`.
3. `CacheReturnExists`: resolve the path → the best-effort claim fails → the
   sweeper judges and removes the tree → the reader returns the now missing
   path. `python/runtime.clj:152-173` does not check the claim outcome or
   recheck the resolved path. The model checks both cache predicates separately
   so the first violation does not hide the second.

These are source-confirmed traces from the model. The checks did not change
or interrupt a real installation.

## PROPOSAL (spec sections 3.2 and 4)

- An artifact ref is `(RuntimeId, digest)`. Each installer has private staging.
  Verification checks the expected digest, trusted source, platform and guest
  protocol. A failed check or an interrupted intent cannot change selection.
  The check is an input to this model, not an implementation of verification.
- Publish immutable bytes before the installer commits selection. A published
  intent holds its target until it commits or fails. The commit changes the
  selected and rollback refs together. Rollback swaps the two refs. Uninstall
  clears the future selection; it does not end any process or change a pin.
- The next gateway reads the selected ref and records its startup claim in
  the same store transaction. Native load can fail after that claim. An old
  gateway and a new gateway can serve different refs. The same gateway cannot
  replace its bound ref. This uses the restart and provisional claim pattern
  from `JailArtifact`; `RuntimeSelectionPrompt` consumes a gateway's boot view.
- A stop or load failure marks that owner dead. Recovery may remove its claim
  after it confirms death for that exact process incarnation. GC checks selection,
  rollback, pending published intents and all process claims. It keeps the
  store lock from judgement through deletion. If its owner stops before deletion,
  a later owner may clear the lock and start a fresh check.

A lock stands for cross-process serialization, not a JVM monitor. The scoped
assumption is same-volume atomic publication and process-crash durability. The
model does not check filesystem power loss, stale owner identity after PID reuse,
trust keys, archive handling, or format migration. The separate release slice
below checks a manifest with all these component types. The baseline does not cover bootstrap wrapper replacement or
optional component removal. A proposal process has one modeled artifact claim;
a real gateway must claim every artifact in its boot view that it can use.
The trusted Python extension host is outside the guest selection. The owner
must still specify whether guest Python may be uninstalled, the concurrent
install conflict policy (last commit wins here), and the storage durability
and cleanup policy.

Weak fairness applies to installer settlement after a successful check and to
recovery of claims with a confirmed dead owner. Settlement can succeed or report
failure. The model does not assume fair GC or guarantee reclamation despite
repeated crashes or continued references. An idle state is permitted.

## PROPOSAL: release tuple and boot catalog

`ReleaseInit` and `ReleaseNext` check the object that the release path must
select as one unit. The manifest contains the engine, build stamp, Python
sidecar, launcher, jail and the full guest catalog. The older catalog contains
Python; the newer one contains Python and Babashka. Each entry stands for one
immutable ref with a release identity. A failed check or an interrupted updater
drops only its staged intent. `CommitRelease` selects the complete manifest and
retains the old one for rollback in the same step. `ClaimRelease` records that
manifest before the new gateway can serve; a later selection or rollback does
not edit the captured view. `CollectFile` may remove a file only after all
selected, rollback, staged and boot references are gone.

The mutants check three boundaries: retain the old stamp in an otherwise new
manifest; omit Babashka from a boot claim; collect a file referenced only by an
old serving gateway. All three are proposal traces, not new source findings.
The baseline retains the four separately moved paths from `bin/vis-agent`.
The release check has no fairness. It assumes verified immutable publication
and process-crash atomicity as in the artifact store, with one updater and two
releases, one old gateway and one new gateway, and no restarts of the same host
identity. It models file ownership, not actual artifact contents or ABI
compatibility. It does not compose filesystem operations with a build or prove
that the installer selects the manifest. Integration must bind release selection
to the same manifest that `RuntimeActivation` pins and `RuntimeSelectionPrompt`
reads. Last-commit-wins and one try per installer are model bounds, not owner
approval. Fair settlement can report failure; it is not a successful-install
liveness proof.

## Checks

EveryState standalone check, one worker, deadlock check on. Times are one
local sample. Depth counts the initial state. Failure counts are search prefixes.
The baseline uses one old release and one update, or one eligible cache tree
with one reader and one sweeper. The small proposal uses one runtime, two digest
slots, one install intent and two process incarnations. The adversarial proposal
uses two runtimes, two digest slots per runtime, two install intents and two
process incarnations. Each installer acts once. Process incarnations do not
reuse an identity after death. Rollback, uninstall and GC can repeat.

| Configuration | Verdict | Distinct / generated | Depth | ms |
|---|---|---:|---:|---:|
| `RuntimeActivation.cfg` (native bundle) | FAIL `BundleSurvivesInterrupt` | 6 / 8 | 4 | 10.12 |
| Inline cache baseline | FAIL `CacheKeepsClaims` | 16 / 29 | 5 | 2.00 |
| Inline cache baseline, return check only | FAIL `CacheReturnExists` | 18 / 36 | 6 | 1.97 |
| Small artifact-store proposal (inline bounds) | PASS, exhaustive | 1,120 / 5,196 | 16 | 20.34 |
| `RuntimeActivation.adversarial.cfg` (artifact store) | PASS, exhaustive | 129,020 / 753,110 | 24 | 4,636.41 |
| Inline release tuple proposal | PASS, exhaustive | 1,007 / 5,429 | 14 | 20.56 |

For the cache checks, keep the constants from `RuntimeActivation.cfg`, set
`INIT CacheInit`, `NEXT CacheNext` and
`INVARIANTS CacheTypeOK CacheKeepsClaims CacheReturnExists`. Remove
`CacheKeepsClaims` to run the return check alone. For the small proposal,
use the adversarial configuration with `RuntimeIds = {"python"}` and
`Installers = {i1}`. For the release tuple, use the baseline constants with
`INIT ReleaseInit`, `NEXT ReleaseNext` and
`INVARIANTS ReleaseTypeOK SelectedReleaseWhole BootCatalogWhole BootCatalogKept`.
Pass inline configuration text to `t.check(path, config=...)`.

Mutants use the adversarial artifact-store bounds or the release tuple bounds
without fairness. Each changes one guard or transition. The checker reports
the named invariant, not a parse error or a deadlock.

| Mutant suffix | Verdict | Distinct / generated | Depth | ms |
|---|---|---:|---:|---:|
| `NoVerify` | FAIL `VerifiedStore` | 35 / 38 | 3 | 2.22 |
| `CollectSelected` | FAIL `SelectionKept` | 2,369 / 7,537 | 5 | 20.30 |
| `CollectRollback` | FAIL `RollbackKept` | 5,727 / 21,492 | 6 | 67.90 |
| `CollectClaimed` | FAIL `ClaimsKept` | 2,367 / 7,500 | 5 | 24.17 |
| `CollectIntent` | FAIL `IntentKept` | 4,120 / 14,140 | 6 | 65.20 |
| `DropLiveClaim` | FAIL `LiveClaim` | 20 / 20 | 2 | 3.10 |
| `HotRebind` | FAIL `OneBinding` | 5,141 / 18,644 | 6 | 52.10 |
| `NoPublishLock` | FAIL `IntentKept` | 34,842 / 172,374 | 10 | 720.41 |
| `TornReleaseCommit` | FAIL `SelectedReleaseWhole` | 18 / 35 | 4 | 2.27 |
| `ClaimPartialCatalog` | FAIL `BootCatalogWhole` | 31 / 71 | 5 | 2.51 |
| `CollectBootRef` | FAIL `BootCatalogKept` | 50 / 116 | 6 | 2.89 |
