# SandboxGrantEpoch

The host checks grant identity when it acknowledges a replacement and again
after audit setup for a runtime with `AuditsPolicyOverRpc`. The configuration
without audit RPC checks the target shared admission rule.

## Code map and review changes

Paths in this table are relative to `src/com/blockether/vis/internal/`.

| Area | Model and source |
|---|---|
| Durable write and live publication | `WriteGrant` updates the store. `PublishGrant` updates the owner present at that time, if any. Child work can run between them. The parent serializes grant requests (`gateway/state.clj:9083–9089,9159–9163`; `sandbox/jail.clj:137–144`). |
| Owner handoff | `OwnSuccessor` clears the old live record, `ReadDurable` reads the saved grant, and `InstallSuccessor` installs a lazy slot and stamps the cache. A grant can arrive between any two steps. The old owner cannot erase the new owner's record, including a pending grant (`loop/environment.clj:401–403,430–450,721–734,952–959,1503–1516,2448–2461`; `sandbox/scoped_policy.clj:242–277`; `sandbox/jail.clj:124–135`). |
| Settings reload and turns | `LockTurn`, `CheckTurnPolicy` and `OpenTurn` separate admission from `StartBlock`. A busy turn can start another block with its old settings. Reload bump, cache capture, policy comparison, stamp advance and close attempt are separate steps. Unlock and idle cleanup are also separate (`loop/environment.clj:1078–1144,2567–2640`). |
| Worker refresh and failure | A stale outer read leads to a second read under the slot lock. The process reads its launch policy separately. Force a replacement before slot publication, then acknowledge by identity or repeat. A failed replacement leaves the grant pending; a failed initial lazy delay caches its error in that turn (`loop/environment.clj:751–756,778–805`; `python/worker.clj:463–474,855–887`; `python/env.clj:841–873,1465–1477,1680–1688`; `sandbox/jail.clj:157–164`). |
| Audit reads and RPC | `ReadAuditOptions`, `ReadAuditPolicy` and `ReadAuditRoots` are separate reads. For the jailed path with a policy, the middle read supplies the roots in the payload. A read or validation failure stops the block. The RPC send, guest apply and host return are separate. An RPC error stops the block before or after guest apply; it does not undo an apply (`loop/python_exec.clj:901-915`; `python/env.clj:165–169,1304–1334`; `python/worker.clj:1305–1328,1457–1465`; `python/worker_peer.clj:133–168,200–210`). |
| Admission | `EnterBlock` records the fixed launch policy and the audit policy at the final grant read. `RetryEntry` discards the preparation if the owner record changed or is stale. The next publication applies to the next block (`loop/python_exec.clj:885-927`; `sandbox/jail.clj:137-155`). |

`CloseIfIdle` checks the epoch before it closes an idle sandbox. Only turn
entry rebuilds for a stale epoch. `CheckTurnPolicy` models that check
separately, so the model can place a reload after it
(`loop/environment.clj:1115–1130,2611–2619`).

## Admission race

After grant 1 is acknowledged and audit returns, grant 2 can replace the
record. The final read rejects the old preparation and retries. The
`NoAdmissionCheck` mutant admits grant 1 and fails
`FreshEntryAfterAckAndAudit`. A publication after admission does not change
the fixed context of that invocation.

For a runtime without audit RPC, `ReadAuditOptions` captures the owner and live
epoch but does not send an audit RPC. The final gate requires the current
owner and epoch and no pending refresh. `CurrentGrantAtEntry` checks these facts and the OS launch
grant at entry. `StaleNoAuditRpcAdmission` skips the final gate and lets a worker
enter after a grant change.

## Bounds and results

One session, two owner epochs, initial grant 0, and up to two changed grants.
`ReleaseBySession` and the cases without audit RPC use one changed grant.
The baseline and the cases without audit RPC use two refresh attempts per
invocation, two serial invocations, and one settings reload. Both blocks can run in one turn.
Reload epochs and grant epochs are separate. The baseline uses weak fairness
for in-flight block steps, not for submission, grants, reload or teardown.
`BlockSettles` means return or failure under that assumption. It does not
promise successful guest execution. A bounded retry can settle as a failure. `StableGrantAtEntry` checks a stable
effective grant only. It is not a latest-at-entry guarantee for every run.

| Configuration | Verdict | Distinct states |
|---|---|---:|
| `SandboxGrantEpoch.cfg` | PASS, exhaustive | 1,303,328 |
| `SandboxGrantEpoch.adversarial.cfg` | PASS, exhaustive | 1,303,328 |
| `SandboxGrantEpoch.no-audit-rpc.cfg` | PASS, exhaustive | 65,403 |

| Mutant | Expected invariant failure |
|---|---|
| `AckBySession` | `OnlyCurrentGrantCanAck` |
| `NoAdmissionCheck` | `FreshEntryAfterAckAndAudit` |
| `ReleaseBySession` | `OnlyOwnerCanRelease` |
| `StaleNoAuditRpcAdmission` | `CurrentGrantAtEntry` |

`AckBySession` clears a newer pending grant. `ReleaseBySession` releases an
entry held by the new owner. Run `bin/check-tla --only SandboxGrantEpoch`.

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
- No runtime or OS probe was run. These checks do not run the implementation.
