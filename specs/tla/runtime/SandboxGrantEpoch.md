# SandboxGrantEpoch

The current code checks the grant record identity when it acknowledges a
replacement. It does not check the grant epoch again when it dispatches a
block. `SandboxGrantEpoch.adversarial.cfg` finds this difference.

## Code map and review changes

Paths in this table are relative to `src/com/blockether/vis/internal/`.

| Area | Model and source |
|---|---|
| Durable write and live publication | `WriteGrant` updates the store. `PublishGrant` updates the owner present at that time, if any. Child work can run between them. The parent serializes grant requests (`gateway/state.clj:8930–8944,8996–9007`; `sandbox/jail.clj:147–154`). |
| Owner handoff | `OwnSuccessor` clears the old live record, `ReadDurable` reads the saved grant, and `InstallSuccessor` installs a lazy slot and stamps the cache. A grant can arrive between any two steps. The old owner cannot erase the new owner's record, including a pending grant (`loop/environment.clj:394–396,423–443,698–715,2311–2339`; `sandbox/scoped_policy.clj:242–277`; `sandbox/jail.clj:134–145`). |
| Settings reload and turns | `LockTurn`, `CheckTurnPolicy` and `OpenTurn` separate admission from `StartBlock`. A busy turn can start another block with its old settings. Reload bump, cache capture, policy comparison, stamp advance and close attempt are separate steps. Unlock and idle cleanup are also separate (`loop/environment.clj:1042–1107,2443–2516`). |
| Worker refresh and failure | A stale outer read leads to a second read under the slot lock. The process reads its launch policy separately. Force a replacement before slot publication, then acknowledge by identity or repeat. A failed replacement leaves the grant pending; a failed initial lazy delay caches its error in that turn (`loop/environment.clj:732–737,759–786`; `python/worker.clj:425–437,769–798`; `python/env.clj:841–873,1462–1468,1653–1676`; `sandbox/jail.clj:167–174`). |
| Audit reads and RPC | `ReadAuditOptions`, `ReadAuditPolicy` and `ReadAuditRoots` are separate reads. For the jailed path with a policy, the middle read supplies the roots in the payload. A read or validation failure stops the block. The RPC send, guest apply and host return are separate. An RPC error stops the block before or after guest apply; it does not undo an apply (`loop/python_exec.clj:887–898`; `python/env.clj:156–160,1295–1325`; `python/worker.clj:1198–1221,1349–1357`; `python/worker_peer.clj:132–162`). |
| Dispatch | `EnterBlock` records the fixed OS launch policy, the guest audit policy, and the current live or fallback grant. Dispatch checks no grant epoch. `FinishBlock` leaves the turn lock held (`loop/python_exec.clj:899–917`; `python/env.clj:2313–2332`). |

## Finding: a grant after acknowledgement can miss the block

1. Write and publish grant 1. Write grant 2 to the store but do not publish
   it to the live record yet.
2. Admit the turn. Capture grant 1 for refresh, launch under grant 1, publish
   the replacement, then acknowledge grant 1.
3. Read audit inputs for grant 1. Send, apply and return from the audit RPC.
4. Publish grant 2 to the live record. Start guest execution. The entry record
   has OS 1, audit 1 and current 2. Grant 2 is still pending.

The parent does not hold the child's turn lock when it publishes. The host
checks for a disposed session but does not check the grant after audit sync
and before the whole-block guest call. The next block can still see the
pending update. This is a source-confirmed freshness gap, not an observed
file-access or kernel-policy bypass.

**PROPOSAL, not in `Next`:** Define the point where a grant applies to a
block. If the rule is latest at dispatch, use a shared admission boundary for
publication and dispatch. A check followed by a separate dispatch leaves a
race. A change need not update a block that was already admitted. The
adversarial configuration tests the narrow case that the grant changes after
the audit RPC returns for an acknowledged grant; other races are not excluded.

## Bounds and results

One session, two owner epochs, initial grant 0, two changed grants (one in
`ReleaseBySession`), two refresh attempts per invocation, two serial
invocations, and one settings reload. Both blocks can run in one turn.
Reload epochs and grant epochs are separate. The baseline uses weak fairness
for in-flight block steps, not for submission, grants, reload or teardown.
`BlockSettles` means return or failure under that assumption. It does not
promise successful guest execution. `StableGrantAtEntry` checks a stable
effective grant only. It is not a latest-at-entry guarantee for every run.

| Configuration | Verdict | Distinct / generated | Depth | Time |
|---|---|---:|---:|---:|
| `SandboxGrantEpoch.cfg` | **PASS**, exhaustive | 1,830,257 / 7,372,184 | 51 | 5,074 ms |
| `SandboxGrantEpoch.adversarial.cfg` | **FAIL**, `FreshEntryAfterAckAndAudit` at step 20 | 93,966 / 302,611 | 21 | 99 ms |
| `SandboxGrantEpoch_AckBySession.cfg` | **FAIL**, `OnlyCurrentGrantCanAck` at step 13 | 7,389 / 24,575 | 14 | 16 ms |
| `SandboxGrantEpoch_ReleaseBySession.cfg` | **FAIL**, `OnlyOwnerCanRelease` at step 2 | 14 / 18 | 3 | 3 ms |

Failure counters are for the search before the first counterexample. In the
acknowledgement mutant, refresh captures grant 1, grant 2 becomes live, and
launch can already read grant 2. The mutant acknowledges grant 1 and clears
grant 2. In the release mutant, owner 1 removes the record of owner 2 after
owner 2 claims it. Each mutant removes one identity check.

Use `vis_everystate.check(path, config=...)` for the two baseline-module
configurations. Use `everystate.check(mutant_path, module_dirs=[runtime_dir])`
for the mutants. Keep deadlock checking on.

Synthetic traces conform to the model for: a second block in a reload-stale
busy turn; publication to a new owner after it reads the store, followed by
old-owner release and refresh; separate audit read epochs; audit read error;
RPC error before and after guest apply; and reuse of a failed lazy delay in the
same turn. These are model traces, not recorded runs of Vis.

## Assumptions and limits

- This models a gateway worker with jail on and a filesystem policy function.
  Epochs stand for versions, not ordered sets of allowed paths. The model does
  not prove kernel enforcement or model audit hints as access decisions.
- `WorkerLifecycle` owns transport loss, process retirement and replacement.
  Successful launch abstracts initialization, including initial audit setup.
  In-flight RPC failure can leave guest policy applied; the model does not
  prove cancellation of a remote operation or repair after worker loss.
- `BlockExecution` owns execution after dispatch and cancellation.
  `SessionTurnRuntime` owns condemned turn detachment and readiness rescue.
  This model limits owner handoff to normal idle or recycle paths and one
  successor. It does not admit a third owner or model rescue on the turn lock.
- `CompareReload` abstracts the settings comparison as equal or changed.
  The model treats authorized grant writes as serial and complete. It does
  not check parent authorization, DB or broadcast failures, restart, or
  recovery from an incomplete publication.
- No runtime or OS probe was run. The finding is a model trace checked
  against the source.
