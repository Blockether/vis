---- MODULE ShellPtyHandles_OpenAdmission ----
EXTENDS Naturals

\* One SessionId and one explicit alias. One index per process generation.
\* JailOwnerReap: ManagedLaunch gives a stable Process and an exit notification.
\* JailArtifact: JailGeneration stays loaded for the life of the host process.
\* JailEgress: Per-call proxy cleanup is separate from the scratch lease.
\* WorkerLifecycle: A non-Task worker child can survive cache eviction.
CONSTANTS MaxGeneration, Origins, OtherChild
VARIABLES current, launch, shell, reader, cacheOpen, childAlive, fault
vars == <<current, launch, shell, reader, cacheOpen, childAlive, fault>>
Gens == 1..MaxGeneration
NoGen == 0
Phases == {"unused", "alive", "exited", "retired"}
CancelStates == {"none", "queued", "handled"}
LaunchStates == {"idle", "spawned", "bridgeReady", "taskReady"}
ClosingStates == {"pendingStop", "sampled", "sampleGap", "drained"}
BridgeStates == {"none", "open", "closed"} \cup ClosingStates
ClientStates == {"none", "accepting", "accepted", "registered", "untracked"}
Faults == {"origin", "token", "stop", "read", "eviction", "detach", "work", "lateAdmission"}

Init ==
    /\ current = NoGen
    /\ launch = "idle"
    /\ shell = [g \in Gens |-> [phase |-> "unused", owner |-> "",
                                 taskLive |-> FALSE, cancel |-> "none", stopped |-> FALSE,
                                 deadline |-> FALSE, pin |-> FALSE,
                                 bridge |-> "none", client |-> "none", sampledClient |-> FALSE]]
    /\ reader = NoGen
    /\ cacheOpen = TRUE
    /\ childAlive = OtherChild
    /\ fault = {}

TypeOK ==
    /\ current \in 0..MaxGeneration
    /\ launch \in LaunchStates
    /\ shell \in [Gens -> [phase: Phases, owner: Origins \cup {""},
                           taskLive: BOOLEAN, cancel: CancelStates, stopped: BOOLEAN,
                           deadline: BOOLEAN, pin: BOOLEAN,
                           bridge: BridgeStates, client: ClientStates, sampledClient: BOOLEAN]]
    /\ reader \in 0..MaxGeneration
    /\ cacheOpen \in BOOLEAN
    /\ childAlive \in BOOLEAN
    /\ fault \subseteq Faults

HasProcess(g) == shell[g].phase \in {"alive", "exited"}
RunningTask(g) == shell[g].taskLive
AliasFree(g) == shell[g].phase = "retired"
Closing(g) == shell[g].bridge \in ClosingStates
PumpOwnsAlias(g) ==
    /\ shell[g].phase = "exited" /\ ~shell[g].stopped
    /\ Closing(g) \/ shell[g].bridge = "closed"
Stopping(g) == shell[g].stopped \/ shell[g].cancel # "none"

\* shell.clj:1747-1755,1856-1876; jail.clj:722-743. The alias lock
\* stays held from the spawn check through publication. A failed native
\* spawn releases its lease and does not publish a generation.
Spawn(g, origin) ==
    /\ cacheOpen /\ launch = "idle"
    /\ g = current + 1
    /\ (IF current = NoGen THEN TRUE ELSE AliasFree(current))
    /\ launch' = "spawned"
    /\ shell' = [shell EXCEPT ![g].phase = "alive", ![g].owner = origin, ![g].pin = TRUE]
    /\ UNCHANGED <<current, reader, cacheOpen, childAlive, fault>>

\* shell.clj:1760-1796; pty_bridge.clj:224-230. The accept thread starts before
\* the Task row or alias is visible. If startup throws after a successful bind,
\* the bridge closes the listener and removes the socket file before it returns the error.
StartBridge(g, bridge) ==
    /\ g = current + 1 /\ launch = "spawned"
    /\ launch' = "bridgeReady"
    /\ shell' = [shell EXCEPT ![g].bridge = bridge]
    /\ UNCHANGED <<current, reader, cacheOpen, childAlive, fault>>
RegisterTask(g) ==
    /\ g = current + 1 /\ launch = "bridgeReady"
    /\ launch' = "taskReady"
    /\ shell' = [shell EXCEPT ![g].taskLive = TRUE]
    /\ UNCHANGED <<current, reader, cacheOpen, childAlive, fault>>
Publish(g) ==
    /\ g = current + 1 /\ launch = "taskReady"
    /\ launch' = "idle" /\ current' = g
    /\ UNCHANGED <<shell, reader, cacheOpen, childAlive, fault>>

\* shell.clj:1116-1146,1817-1837. sameWork includes matching command and cwd.
\* A rejected request has no effect, so it is not a separate action.
Reissue(g, caller, sameWork) ==
    /\ cacheOpen /\ launch = "idle" /\ g = current
    /\ HasProcess(g) /\ ~Stopping(g) /\ ~Closing(g)
    /\ shell[g].bridge # "closed"
    /\ sameWork
    /\ caller = shell[g].owner
    /\ fault' = fault
        \cup (IF caller # shell[g].owner THEN {"origin"} ELSE {})
        \cup (IF ~sameWork THEN {"work"} ELSE {})
    /\ UNCHANGED <<current, launch, shell, reader, cacheOpen, childAlive>>

\* shell.clj:1829-1837,2169-2193,2248-2287. Use the same entry for
\* authorization and the returned handle or write. NoGen means no token.
\* The log open can occur later. The captured entry keeps its generation path.
Access(g, caller, token, op) ==
    /\ cacheOpen /\ g = current
    /\ op = "log" \/ (shell[g].phase = "alive" /\ (op = "send" \/ ~Stopping(g)))
    /\ op # "log" \/ reader = NoGen
    /\ caller = shell[g].owner
    /\ token = NoGen \/ token = g
    /\ reader' = IF op = "log" THEN g ELSE reader
    /\ fault' = fault
        \cup (IF caller # shell[g].owner THEN {"origin"} ELSE {})
        \cup (IF token # NoGen /\ token # g THEN {"token"} ELSE {})
    /\ UNCHANGED <<current, launch, shell, cacheOpen, childAlive>>

\* shell.clj:1750-1753,2177-2193. The first log takes the alias path;
\* replacements use a fresh path. Each log slot denotes that immutable path.
LogSlot(g) == IF g > 1 THEN g ELSE 1
ReadLog ==
    /\ reader # NoGen
    /\ fault' = fault \cup (IF \E g \in Gens :
          g > reader /\ LogSlot(g) = LogSlot(reader)
          /\ (g <= current \/ (g = current + 1 /\ launch # "idle"))
          THEN {"read"} ELSE {})
    /\ reader' = NoGen
    /\ UNCHANGED <<current, launch, shell, cacheOpen, childAlive>>

\* shell.clj:1663-1671,2498-2499; task.clj:384-425. SDK cancellation
\* uses a Task generation, not an alias. The callback can run later.
RequestCancel(g) ==
    /\ RunningTask(g) /\ HasProcess(g) /\ ~PumpOwnsAlias(g) /\ shell[g].cancel = "none"
    /\ shell' = [shell EXCEPT ![g].cancel = "queued"]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

\* shell.clj:1676,1797-1803. The deadline can pass its promise check before
\* the pump delivers completion, then wait for the alias lock.
QueueDeadline(g) ==
    /\ g = current /\ shell[g].phase = "alive" /\ ~shell[g].deadline
    /\ shell' = [shell EXCEPT ![g].deadline = TRUE]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

\* shell.clj:1320-1335; pty_bridge.clj:218-223. Stop requests a kill and
\* closes the bridge. It does not prove that the process has exited.
BeginClose(g) == IF shell[g].bridge = "open" THEN "pendingStop" ELSE shell[g].bridge

RunStop(g, reason) ==
    /\ IF reason = "cancel" THEN shell[g].cancel = "queued" ELSE shell[g].deadline
    /\ launch = "idle"
    /\ \A k \in Gens : ~Closing(k) /\ ~PumpOwnsAlias(k)
    /\ LET target == current
           acts == /\ target # NoGen
                   /\ target = g
                   /\ HasProcess(target) /\ ~shell[target].stopped
                   /\ (reason # "deadline" \/ shell[target].phase = "alive")
           done == [shell EXCEPT ![g].cancel = (IF reason = "cancel" THEN "handled" ELSE @),
                                 ![g].deadline = (IF reason = "deadline" THEN FALSE ELSE @)]
       IN /\ shell' = IF acts THEN
                         [done EXCEPT ![target].stopped = TRUE,
                                      ![target].bridge = BeginClose(target)]
                      ELSE done
          /\ fault' = fault \cup (IF acts /\ target # g THEN {"stop"} ELSE {})
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive>>

\* pty.clj:73-78; shell.clj:1370-1378. The managed Process ends. The
\* pump can still be draining, and the alias still owns its old process.
Exit(g) ==
    /\ shell[g].phase = "alive"
    /\ shell' = [shell EXCEPT ![g].phase = "exited"]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

\* jail.clj:709-714. Only the Process.onExit callback releases this lease.
Unpin(g) ==
    /\ shell[g].phase \in {"exited", "retired"}
    /\ shell[g].pin
    /\ shell' = [shell EXCEPT ![g].pin = FALSE]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

\* shell.clj:1300-1317,1673-1700; task.clj:149-196. Pump retirement
\* checks identity under the alias lock. Task settlement waits for cancel.
\* The pending deadline callback is not part of Task settlement.
CanRetire(g) ==
    /\ launch = "idle"
    /\ shell[g].phase = "exited" /\ shell[g].cancel # "queued"

BeginRetire(g) ==
    /\ CanRetire(g) /\ current = g /\ shell[g].bridge = "open"
    /\ shell' = [shell EXCEPT ![g].bridge = BeginClose(g)]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

Retire(g) ==
    /\ CanRetire(g)
    /\ IF current = g THEN shell[g].bridge \in {"none", "closed"} ELSE TRUE
    /\ shell' = [shell EXCEPT ![g].phase = "retired"]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

\* task.clj:172-196 publishes the terminal row after the alias lock is free.
SettleTask(g) ==
    /\ RunningTask(g) /\ AliasFree(g)
    /\ shell' = [shell EXCEPT ![g].taskLive = FALSE]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

\* pty_bridge.clj:205-223. The reset both takes the snapshot and closes
\* admission. Close captured sockets and then the listener outside that step.
CloseSnapshot(g, atomic) ==
    /\ shell[g].bridge = "pendingStop"
    /\ shell' = [shell EXCEPT ![g].bridge = IF atomic THEN "sampled" ELSE "sampleGap",
                  ![g].sampledClient = (shell[g].client = "registered")]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>
CloseClient(g) ==
    /\ shell[g].bridge \in {"sampled", "sampleGap"}
    /\ shell' = [shell EXCEPT ![g].bridge = "drained", ![g].sampledClient = FALSE,
                  ![g].client = IF shell[g].sampledClient THEN "none"
                                ELSE IF @ = "registered" THEN "untracked" ELSE @]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>
CloseListener(g) ==
    /\ shell[g].bridge = "drained"
    /\ shell' = [shell EXCEPT ![g].bridge = "closed",
                  ![g].client = (IF @ = "accepting" THEN "none" ELSE @)]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>

\* Accept may complete after the snapshot. Registration checks the same set
\* and closes a returned socket if admission has closed.
AdmissionOpen(g) == shell[g].bridge \in {"open", "pendingStop", "sampleGap"}
BeginAccept(g) ==
    /\ AdmissionOpen(g) /\ shell[g].client = "none"
    /\ shell' = [shell EXCEPT ![g].client = "accepting"]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>
Accept(g) ==
    /\ shell[g].client = "accepting"
    /\ shell' = [shell EXCEPT ![g].client = "accepted"]
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive, fault>>
RegisterClient(g, requireOpen) ==
    /\ shell[g].client = "accepted"
    /\ shell' = [shell EXCEPT ![g].client = IF AdmissionOpen(g) \/ ~requireOpen THEN "registered" ELSE "none"]
    /\ fault' = fault \cup (IF ~AdmissionOpen(g) /\ ~requireOpen THEN {"lateAdmission"} ELSE {})
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive>>

\* pty_bridge.clj:167-171,181-199,299-310. Client EOF or detach drops
\* the connection, not the process or its scratch lease.
Detach(g, preserveProcess) ==
    /\ shell[g].client \in {"registered", "untracked"}
    /\ shell' = [shell EXCEPT ![g].client = "none",
                  ![g].phase = IF preserveProcess THEN @ ELSE "exited"]
    /\ fault' = fault \cup (IF shell'[g].phase # shell[g].phase \/
                              shell'[g].pin # shell[g].pin THEN {"detach"} ELSE {})
    /\ UNCHANGED <<current, launch, reader, cacheOpen, childAlive>>

\* loop/environment.clj:1563-1571; python/worker.clj:999-1013.
\* A named shell Task blocks eviction. Other worker children can remain.
Evict(allowEvict, keepChildren) ==
    /\ launch = "idle"
    /\ cacheOpen /\ allowEvict
    /\ cacheOpen' = FALSE
    /\ UNCHANGED <<current, launch, shell, reader>>
    /\ childAlive' = IF keepChildren THEN childAlive ELSE FALSE
    /\ fault' = fault \cup (IF childAlive' # childAlive THEN {"eviction"} ELSE {})
Resume ==
    /\ ~cacheOpen /\ cacheOpen' = TRUE
    /\ UNCHANGED <<current, launch, shell, reader, childAlive, fault>>
OtherChildExit ==
    /\ childAlive /\ childAlive' = FALSE
    /\ UNCHANGED <<current, launch, shell, reader, cacheOpen, fault>>

Step(preserveProcess, allowEvict, keepChildren) ==
    \/ \E g \in Gens :
        \/ \E origin \in Origins :
            \/ Spawn(g, origin)
            \/ \E sameWork \in BOOLEAN : Reissue(g, origin, sameWork)
            \/ \E op \in {"log", "send", "attach"}, token \in 0..MaxGeneration :
                (op # "attach" \/ token = NoGen) /\ (token = NoGen \/ token <= current)
                /\ Access(g, origin, token, op)
        \/ \E bridge \in {"open", "none"} : StartBridge(g, bridge)
        \/ RegisterTask(g) \/ Publish(g)
        \/ RequestCancel(g) \/ QueueDeadline(g)
        \/ \E reason \in {"cancel", "deadline"} : RunStop(g, reason)
        \/ Exit(g) \/ Unpin(g) \/ BeginRetire(g) \/ Retire(g) \/ SettleTask(g)
        \/ CloseSnapshot(g, TRUE) \/ CloseClient(g) \/ CloseListener(g)
        \/ BeginAccept(g) \/ Accept(g) \/ RegisterClient(g, FALSE) \/ Detach(g, preserveProcess)
    \/ ReadLog \/ Evict(allowEvict, keepChildren) \/ Resume \/ OtherChildExit
    \/ UNCHANGED vars

NoLiveTask == \A g \in Gens : ~RunningTask(g)
Next == Step(TRUE, NoLiveTask, TRUE)
KillOnDetachNext == Step(FALSE, NoLiveTask, TRUE)
ProcessPhaseEvictionNext == Step(TRUE, \A g \in Gens : ~HasProcess(g), TRUE)

LiveOwnsAlias == \A g \in Gens : HasProcess(g) => (g = current \/ (g = current + 1 /\ launch # "idle"))
ScratchWhileAlive == \A g \in Gens : shell[g].phase = "alive" => shell[g].pin
OriginBound == "origin" \notin fault
ReissueMatchesWork == "work" \notin fault
TokenBound == "token" \notin fault
StopOwnGeneration == "stop" \notin fault
ReadOwnLog == "read" \notin fault
EvictionKeepsChildren == "eviction" \notin fault
DetachKeepsProcess == "detach" \notin fault
CacheRetainsNamedTask == ~cacheOpen => \A g \in Gens : ~RunningTask(g)
ClosedBridgeHasNoClient == \A g \in Gens :
    shell[g].bridge = "closed" => shell[g].client \notin {"registered", "untracked"}
NoClientLostAtReset == \A g \in Gens : shell[g].client # "untracked"
NoRegistrationAfterClose == "lateAdmission" \notin fault
NoClientBeforeTask == \A g \in Gens :
    g > current /\ ~RunningTask(g) => shell[g].client # "registered"
====
