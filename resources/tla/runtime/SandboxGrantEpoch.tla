---- MODULE SandboxGrantEpoch ----
EXTENDS Integers, GuestRuntimeIdentity

\* WorkerLifecycle owns process loss. BlockExecution owns guest execution.
\* SessionTurnRuntime owns abnormal turn detachment. Live grants use neither lock.
CONSTANTS MaxGrants, MaxAttempts, MaxInvocations, MaxReloads
VARIABLES g, env, reload, turn, block, entry, violations
vars == <<g, env, reload, turn, block, entry, violations>>

None == -1
Epochs == 0..MaxGrants
MaybeEpochs == Epochs \cup {None}
BlankBlock == [step |-> "idle", id |-> 0, tries |-> 0, start |-> None,
               captured |-> None, launch |-> None, ack |-> None,
               options |-> None, policy |-> None, roots |-> None,
               auditDoneLive |-> None, admitEpoch |-> None, admitOwner |-> 0]
NoEntry == [os |-> None, audit |-> None, current |-> None, start |-> None,
            ack |-> None, auditDoneLive |-> None, config |-> None,
            reload |-> None, grantCurrent |-> TRUE]

InitFor(runtime) ==
    /\ g = [owner |-> 1, durable |-> 0, publishing |-> FALSE,
            live |-> None, stale |-> FALSE, oldReleased |-> FALSE]
    /\ env = [runtime |-> runtime, cached |-> 1, opening |-> "idle", saved |-> 0, config |-> 0,
              stamp |-> 0, slot |-> 0, slotFailed |-> FALSE,
              retired |-> FALSE, afterUnlock |-> FALSE, audit |-> 0]
    /\ reload = [epoch |-> 0, step |-> "idle", checkedOwner |-> 0]
    /\ turn = "idle"
    /\ block = BlankBlock
    /\ entry = NoEntry
    /\ violations = [release |-> FALSE, ack |-> FALSE, failure |-> FALSE]

Init == InitFor(GuestA)
InitWithoutAuditRpc == InitFor(GuestB)

Effective == IF g.live = None THEN env.saved ELSE g.live
Busy == turn # "idle"

\* gateway/state.clj:9083-9089. The parent writes the store before updating the
\* live record. Other grant writes are serialized; child work can run here.
WriteGrant ==
    /\ ~g.publishing
    /\ g.durable < MaxGrants
    /\ g' = [g EXCEPT !.durable = @ + 1, !.publishing = TRUE]
    /\ UNCHANGED <<env, reload, turn, block, entry, violations>>

\* sandbox/jail.clj:137-144. Broadcast can delay this step. No live owner
\* means there is no record to update. Use the owner at publication time.
PublishGrant ==
    /\ g.publishing
    /\ g' = [g EXCEPT !.publishing = FALSE,
                      !.live = IF g.owner = 0 THEN None ELSE g.durable,
                      !.stale = (g.owner # 0)]
    /\ UNCHANGED <<env, reload, turn, block, entry, violations>>

\* loop/environment.clj:721-734; sandbox/jail.clj:124-129. Claim replaces
\* any live record before the new environment reads the durable grant.
OwnSuccessor ==
    /\ turn \in {"idle", "recycle"}
    /\ env.cached = 1
    /\ env.opening = "idle"
    /\ g.owner # 2
    /\ g' = [g EXCEPT !.owner = 2, !.live = None, !.stale = FALSE]
    /\ env' = [env EXCEPT !.opening = "read"]
    /\ UNCHANGED <<reload, turn, block, entry, violations>>

\* loop/environment.clj:430-450,727-734. A write before this read can be in
\* the snapshot before the writer publishes it to the new live record.
ReadDurable ==
    /\ env.opening = "read"
    /\ env' = [env EXCEPT !.opening = "install", !.saved = g.durable,
                          !.config = reload.epoch]
    /\ UNCHANGED <<g, reload, turn, block, entry, violations>>

\* loop/environment.clj:952-959,1503-1516,2429-2433,2448-2461. Install a lazy slot, stamp it
\* with the current reload epoch, then dispose the old environment.
InstallSuccessor ==
    /\ env.opening = "install"
    /\ env' = [env EXCEPT !.cached = 2, !.opening = "idle",
                          !.stamp = reload.epoch, !.slot = None,
                          !.slotFailed = FALSE, !.retired = FALSE, !.audit = None]
    /\ turn' = IF turn = "recycle"
               THEN IF g.oldReleased THEN "ready" ELSE "disposeOld"
               ELSE turn
    /\ UNCHANGED <<g, reload, block, entry, violations>>

\* loop/environment.clj:401-403; sandbox/jail.clj:131-135. A late release
\* from owner 1 must not erase owner 2 or its pending grant.
ReleaseOwner1(matches) ==
    /\ (turn \in {"idle", "disposeOld"} \/
        (g.owner = 2 /\ env.cached = 2))
    /\ ~g.oldReleased
    /\ g' = [g EXCEPT !.oldReleased = TRUE,
                      !.owner = IF matches THEN 0 ELSE @,
                      !.live = IF matches THEN None ELSE @,
                      !.stale = IF matches THEN FALSE ELSE @]
    /\ env' = IF matches /\ env.cached = 1
              THEN [env EXCEPT !.slot = None, !.slotFailed = FALSE, !.retired = TRUE,
                                 !.audit = None]
              ELSE env
    /\ turn' = IF turn = "disposeOld" THEN "ready" ELSE turn
    /\ violations' = [violations EXCEPT !.release = (@ \/ (matches /\ g.owner # 1))]
    /\ UNCHANGED <<reload, block, entry>>

Release == ReleaseOwner1(g.owner = 1)

\* loop/environment.clj:1078-1144. A reload bumps the global stamp, compares
\* the captured cache entry, then advances that entry or tries idle disposal.
BumpReload ==
    /\ reload.step = "idle"
    /\ reload.epoch < MaxReloads
    /\ reload' = [reload EXCEPT !.epoch = @ + 1, !.step = "capture"]
    /\ UNCHANGED <<g, env, turn, block, entry, violations>>

CaptureReloadEntry ==
    /\ reload.step = "capture"
    /\ reload' = [reload EXCEPT !.step = "compare", !.checkedOwner = env.cached]
    /\ UNCHANGED <<g, env, turn, block, entry, violations>>

CompareReload(changed) ==
    /\ reload.step = "compare"
    /\ reload' = [reload EXCEPT !.step = IF changed THEN "close" ELSE "stamp"]
    /\ UNCHANGED <<g, env, turn, block, entry, violations>>

AdvanceReloadStamp ==
    /\ reload.step = "stamp"
    /\ env' = IF reload.checkedOwner = env.cached /\ env.stamp < reload.epoch
              THEN [env EXCEPT !.stamp = reload.epoch] ELSE env
    /\ reload' = [reload EXCEPT !.step = "idle"]
    /\ UNCHANGED <<g, turn, block, entry, violations>>

CloseIfIdle == IF ~Busy /\ env.stamp < reload.epoch
               THEN [env EXCEPT !.slot = None, !.retired = TRUE, !.audit = None] ELSE env

AfterUnlockCleanup ==
    /\ env.afterUnlock
    /\ env' = [CloseIfIdle EXCEPT !.afterUnlock = FALSE]
    /\ UNCHANGED <<g, reload, turn, block, entry, violations>>

TryReloadClose ==
    /\ reload.step = "close"
    /\ env' = CloseIfIdle
    /\ reload' = [reload EXCEPT !.step = "idle"]
    /\ UNCHANGED <<g, turn, block, entry, violations>>

\* loop/environment.clj:1115-1130,2611-2619. Idle close also checks the epoch,
\* but only turn entry rebuilds for a stale epoch.
\* CloseIfIdle and CheckTurnPolicy keep close and rebuild separate, so a reload
\* can occur after the turn checks the epoch.
LockTurn ==
    /\ ~Busy
    /\ env.opening = "idle"
    /\ g.owner # 0
    /\ block.id < MaxInvocations
    /\ (env.stamp < reload.epoch \/ (~env.retired /\ ~env.slotFailed))
    /\ (env.stamp < reload.epoch => env.cached = 1)
    /\ turn' = "check"
    /\ UNCHANGED <<g, env, reload, block, entry, violations>>

CheckTurnPolicy ==
    /\ turn = "check"
    /\ (env.stamp < reload.epoch => env.cached = 1)
    /\ turn' = IF env.stamp < reload.epoch THEN "recycle" ELSE "ready"
    /\ UNCHANGED <<g, env, reload, block, entry, violations>>

OpenTurn ==
    /\ turn = "ready"
    /\ turn' = "active"
    /\ UNCHANGED <<g, env, reload, block, entry, violations>>

\* loop/environment.clj:2628-2640. The unlocked path can close a stale slot
\* later; it must race other lock acquisitions after this step.
UnlockTurn ==
    /\ turn = "active"
    /\ block.step = "idle"
    /\ turn' = "idle"
    /\ env' = [env EXCEPT !.afterUnlock = TRUE]
    /\ UNCHANGED <<g, reload, block, entry, violations>>

\* loop/python_exec.clj:885-927,940-942. A busy turn can request its next block
\* without comparing settings epochs, but still refreshes the live grant.
StartBlock ==
    /\ turn = "active"
    /\ block.step = "idle"
    /\ block.id < MaxInvocations
    /\ block' = [BlankBlock EXCEPT !.step = "check", !.id = block.id + 1,
                                    !.start = Effective]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

\* python/env.clj:1671-1688,841-858. Clean skips refresh; the slot can be
\* lazy, ready, or a failed lazy delay. The stale path reads under the lock.
ReadGrant ==
    /\ block.step = "check"
    /\ block' = [block EXCEPT !.step = IF g.stale THEN "refresh"
                    ELSE IF env.slotFailed THEN "failedDelay"
                    ELSE IF env.slot = None THEN "launch" ELSE "auditOptions"]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

ForceFailedDelay ==
    /\ block.step = "failedDelay"
    /\ block' = [block EXCEPT !.step = "idle"]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

ReadPending ==
    /\ block.step = "refresh"
    /\ g.stale
    /\ block.tries < MaxAttempts
    /\ block' = [block EXCEPT !.step = "launch", !.captured = g.live,
                              !.tries = @ + 1]
    /\ env' = [env EXCEPT !.slot = None, !.slotFailed = FALSE, !.audit = None]
    /\ UNCHANGED <<g, reload, turn, entry, violations>>

\* loop/environment.clj:751-756,778-805; python/worker.clj:463-474,855-887.
\* The OS launch snapshot is independent of the captured grant record.
ReadLaunch ==
    /\ block.step = "launch"
    /\ block' = [block EXCEPT !.step = "build", !.launch = Effective]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

\* python/env.clj:841-873,1465-1477,1671-1688. A lazy delay caches failure.
\* A failed forced replacement is not installed and does not acknowledge.
LazyBuildFails ==
    /\ block.step = "build"
    /\ block.captured = None
    /\ block' = [block EXCEPT !.step = "idle"]
    /\ env' = [env EXCEPT !.slotFailed = TRUE]
    /\ UNCHANGED <<g, reload, turn, entry, violations>>

ReplacementFails ==
    /\ block.step = "build"
    /\ block.captured # None
    /\ block' = [block EXCEPT !.step = "idle"]
    /\ violations' = [violations EXCEPT !.failure = (@ \/ ~g.stale)]
    /\ UNCHANGED <<g, env, reload, turn, entry>>

BuildSucceeds ==
    /\ block.step = "build"
    /\ env' = [env EXCEPT !.slot = block.launch]
    /\ block' = [block EXCEPT !.step = IF block.captured = None
                                     THEN "auditOptions" ELSE "ack"]
    /\ UNCHANGED <<g, reload, turn, entry, violations>>

\* sandbox/jail.clj:157-164; python/env.clj:1680-1688. Only acknowledge the
\* same live record; on a mismatch loop to the read under the slot lock.
Acknowledge(matches) ==
    /\ block.step = "ack"
    /\ g' = [g EXCEPT !.stale = IF matches THEN FALSE ELSE @]
    /\ block' = [block EXCEPT !.step = IF matches THEN "auditOptions" ELSE "refresh",
                              !.ack = IF matches THEN block.captured ELSE @]
    /\ violations' = [violations EXCEPT !.ack = (@ \/
                                      (matches /\ block.captured # g.live))]
    /\ UNCHANGED <<env, reload, turn, entry>>

Ack == Acknowledge(block.captured = g.live)

\* Capture the grant before entry in both slots. If AuditsPolicyOverRpc holds,
\* send audit options over RPC (loop/python_exec.clj:885-915).
ReadAuditOptions ==
    /\ block.step = "auditOptions"
    /\ block' = [block EXCEPT !.step = IF AuditsPolicyOverRpc(env.runtime) THEN "auditPolicy" ELSE "enter",
                              !.options = g.live,
                              !.admitEpoch = g.live, !.admitOwner = g.owner]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

\* python/env.clj:1311-1322. policy-fn and roots-fn have distinct live reads.
\* With a policy, the jailed path uses policy, not roots, to make the payload.
ReadAuditPolicy ==
    /\ block.step = "auditPolicy"
    /\ block' = [block EXCEPT !.step = "auditRoots", !.policy = Effective]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

ReadAuditRoots ==
    /\ block.step = "auditRoots"
    /\ block' = [block EXCEPT !.step = "auditSend", !.roots = Effective]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

\* python/env.clj:1311-1328. A policy or roots error, or empty read set,
\* propagates before eval. A confine RPC error can precede guest apply or follow it.
AuditReadFails ==
    /\ block.step \in {"auditPolicy", "auditRoots", "auditSend"}
    /\ block' = [block EXCEPT !.step = "idle"]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

SendAudit ==
    /\ block.step = "auditSend"
    /\ block' = [block EXCEPT !.step = "auditInFlight"]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

ApplyAudit ==
    /\ block.step = "auditInFlight"
    /\ block' = [block EXCEPT !.step = "auditApplied"]
    /\ env' = [env EXCEPT !.audit = block.policy]
    /\ UNCHANGED <<g, reload, turn, entry, violations>>

AuditRpcFails ==
    /\ block.step \in {"auditInFlight", "auditApplied"}
    /\ block' = [block EXCEPT !.step = "idle"]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

AuditReturns ==
    /\ block.step = "auditApplied"
    /\ block' = [block EXCEPT !.step = "enter", !.auditDoneLive = Effective]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

\* loop/python_exec.clj:920-927. This read is the point of admission.
\* Target for runtime/execution.clj: check the slot without audit RPC here too.
CurrentGrant == block.admitOwner = env.cached /\ block.admitOwner = g.owner /\
                block.admitEpoch = g.live /\ ~g.stale
EnterIf(current) ==
    /\ block.step = "enter" /\ current
    /\ entry' = [os |-> env.slot, audit |-> env.audit, current |-> Effective,
                 start |-> block.start, ack |-> block.ack,
                 auditDoneLive |-> block.auditDoneLive, config |-> env.config,
                 reload |-> reload.epoch, grantCurrent |-> CurrentGrant]
    /\ block' = [block EXCEPT !.step = "running"]
    /\ UNCHANGED <<g, env, reload, turn, violations>>

EnterBlock == EnterIf(CurrentGrant)
RetryEntry ==
    /\ block.step = "enter" /\ ~CurrentGrant
    /\ block' = [BlankBlock EXCEPT !.step = IF block.tries < MaxAttempts THEN "check" ELSE "idle",
                                   !.id = block.id, !.tries = block.tries, !.start = block.start]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

\* Abstract return from guest execution; the turn lock remains held.
FinishBlock ==
    /\ block.step = "running"
    /\ block' = [block EXCEPT !.step = "idle"]
    /\ UNCHANGED <<g, env, reload, turn, entry, violations>>

Idle == block.step = "idle" /\ UNCHANGED vars
OtherProgress == ReadGrant \/ ForceFailedDelay \/ ReadPending \/ ReadLaunch \/ LazyBuildFails \/
                 ReplacementFails \/
                 BuildSucceeds \/ ReadAuditOptions \/ ReadAuditPolicy \/
                 ReadAuditRoots \/ AuditReadFails \/ SendAudit \/ ApplyAudit \/
                 AuditRpcFails \/ AuditReturns \/ RetryEntry \/ FinishBlock
Progress == Ack \/ EnterBlock \/ OtherProgress
OtherNext == Idle \/ WriteGrant \/ PublishGrant \/ OwnSuccessor \/ ReadDurable \/
             InstallSuccessor \/ BumpReload \/ CaptureReloadEntry \/ (\E changed \in BOOLEAN : CompareReload(changed)) \/
             AdvanceReloadStamp \/ TryReloadClose \/ AfterUnlockCleanup \/ LockTurn \/
             CheckTurnPolicy \/ OpenTurn \/ UnlockTurn \/ StartBlock
Next == OtherNext \/ Release \/ Progress
Spec == Init /\ [][Next]_vars /\ WF_vars(Progress)

TypeOK ==
    /\ g \in [owner : 0..2, durable : Epochs, publishing : BOOLEAN,
             live : MaybeEpochs, stale : BOOLEAN, oldReleased : BOOLEAN]
    /\ env \in [runtime : GuestIds, cached : 1..2, opening : {"idle", "read", "install"}, saved : Epochs,
               config : 0..MaxReloads, stamp : 0..MaxReloads, slot : MaybeEpochs,
               slotFailed : BOOLEAN, retired : BOOLEAN, afterUnlock : BOOLEAN,
               audit : MaybeEpochs]
    /\ reload \in [epoch : 0..MaxReloads, step : {"idle", "capture", "compare", "stamp", "close"},
                  checkedOwner : 0..2]
    /\ turn \in {"idle", "check", "recycle", "disposeOld", "ready", "active"}
    /\ block.step \in {"idle", "check", "refresh", "launch", "build", "ack",
                       "auditOptions", "auditPolicy", "auditRoots", "auditSend",
                       "auditInFlight", "auditApplied", "enter", "running", "failedDelay"}
    /\ block.id \in 0..MaxInvocations
    /\ block.tries \in 0..MaxAttempts
    /\ {block.start, block.captured, block.launch, block.ack, block.options,
        block.policy, block.roots, block.auditDoneLive, block.admitEpoch} \subseteq MaybeEpochs
    /\ block.admitOwner \in 0..2
    /\ entry \in [os : MaybeEpochs, audit : MaybeEpochs, current : MaybeEpochs,
                 start : MaybeEpochs, ack : MaybeEpochs, auditDoneLive : MaybeEpochs,
                 config : None..MaxReloads, reload : None..MaxReloads, grantCurrent : BOOLEAN]
    /\ violations \in [release : BOOLEAN, ack : BOOLEAN, failure : BOOLEAN]

OnlyOwnerCanRelease == ~violations.release
OnlyCurrentGrantCanAck == ~violations.ack
FailedBuildKeepsGrantPending == ~violations.failure

StableGrantAtEntry ==
    (entry.current # None /\ entry.current = entry.start) =>
        /\ entry.os = entry.current
        /\ (AuditsPolicyOverRpc(env.runtime) => entry.audit = entry.current)

CurrentGrantAtEntry == entry.grantCurrent /\ (entry.current # None => entry.os = entry.current)

\* Select the race after successful
\* audit return for the acknowledged grant, not any earlier race.
FreshEntryAfterAckAndAudit ==
    (entry.ack # None /\ entry.audit = entry.ack /\
     entry.auditDoneLive = entry.ack /\ entry.current > entry.ack) =>
        /\ entry.os = entry.current
        /\ entry.audit = entry.current

BlockSettles == (block.step # "idle") ~> (block.step = "idle")
====
