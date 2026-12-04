---- MODULE JailOwnerReap_NoOwnerRecordGuard ----
EXTENDS Naturals
CONSTANTS Hosts, Modes
VARIABLES host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse
vars == <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* JailArtifact: one JailGeneration per host. Both versions use the same markers.
\* JailEgress: the live-ports journal has the same owner key but a different lifetime.
\* The owner key is <<Pid(h), h>>. The index h is a distinct start time.
Pid(h) == IF h = 3 THEN 1 ELSE h
ProviderVersion(h) == IF h = 1 THEN "old" ELSE "new"
RecognizesMark(h, t) == ProviderVersion(h) = ProviderVersion(t) \/ "changedMark" \notin Modes
IsLive(h) == host[h] \notin {"new", "dead"}
StartTimeOwnsPid(h, t) == h = t
ReportsLive(t) == \E h \in Hosts :
  /\ Pid(h) = Pid(t)
  /\ IsLive(h)
  /\ StartTimeOwnsPid(h, t)
  /\ (t # 1 \/ ~noStart)
HasReplacement(t) == \E h \in Hosts : h # t /\ Pid(h) = Pid(t) /\ IsLive(h)
IsMarked(h) == child[h] \in {"marked", "stopped"}
PreReadyMarked(h) == child[h] \in {"markedPending", "stoppedPending"}
HasResources(h) == IsMarked(h) \/ h \in sockets
HasNativeMark(h) == IsMarked(h) \/ PreReadyMarked(h)
UnknownOwner(t) == noStart /\ IsLive(1) /\ Pid(1) = Pid(t)
Sweeping(h) == host[h] \in {"boot", "ownSweep"}

Init ==
  /\ host = [h \in Hosts |-> "new"]
  /\ child = [h \in Hosts |-> "unused"]
  /\ records = {}
  /\ sockets = {}
  /\ helpers = [h \in Hosts |-> {}]
  /\ eligible = [h \in Hosts |-> {}]
  /\ examined = [h \in Hosts |-> {}]
  /\ callback = {}
  /\ retried = {}
  /\ liveSockets = {}
  /\ noStart = FALSE
  /\ listed = [h \in Hosts |-> {}]
  /\ seen = [h \in Hosts |-> {}]
  /\ target = [h \in Hosts |-> 0]
  /\ step = [h \in Hosts |-> "list"]
  /\ liveChildKill = FALSE
  /\ liveSocketReap = FALSE
  /\ skippedReuse = FALSE

\* jail.clj:255-274,322-338,724-737: only a successful write admits use.
\* Host 1 has the old provider; 2 and 3 have a newer reader. Host 3 reuses PID 1.
Claim(h, written) ==
  /\ host[h] = "new"
  /\ (h # 3 \/ host[1] = "dead")
  /\ (written \/ ("write" \in Modes /\ h = 1))
  /\ host' = IF written THEN [host EXCEPT ![h] = "boot"] ELSE [host EXCEPT ![h] = "ready"]
  /\ records' = IF written THEN records \cup {h} ELSE records
  /\ UNCHANGED <<child, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:243-253. Claim has already recorded a start time.
LoseStartMetadata ==
  /\ "noStart" \in Modes
  /\ IsLive(1)
  /\ ~noStart
  /\ noStart' = TRUE
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback,
                 retried, liveSockets, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:322-338. Save the list before the first liveness read.
ListRecords(h) ==
  /\ host[h] = "boot"
  /\ step[h] = "list"
  /\ listed' = [listed EXCEPT ![h] = records \ {h}]
  /\ step' = [step EXCEPT ![h] = "read"]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

CanRead(h, t) ==
  /\ host[h] = "boot"
  /\ step[h] = "read"
  /\ t \in listed[h] \ seen[h]

\* jail.clj:329-338. Check each listed record once. Two hosts can read one record.
ReadLiveRecord(h, t) ==
  /\ CanRead(h, t)
  /\ (ReportsLive(t) \/ UnknownOwner(t))
  /\ seen' = [seen EXCEPT ![h] = @ \cup {t}]
  /\ skippedReuse' = (skippedReuse \/ (~IsLive(t) /\ HasReplacement(t) /\ HasResources(t)))
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, target, step, liveChildKill, liveSocketReap>>

ReadDeadRecord(h, t) ==
  /\ CanRead(h, t)
  /\ ~ReportsLive(t)
  /\ ~UnknownOwner(t)
  /\ seen' = [seen EXCEPT ![h] = @ \cup {t}]
  /\ step' = [step EXCEPT ![h] = "readRoot"]
  /\ target' = [target EXCEPT ![h] = t]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:288-320. Read the recorded root. Skip the sweep if the read fails.
ReadRoot(h, ok, requireReadable) ==
  /\ host[h] = "boot"
  /\ step[h] = "readRoot"
  /\ (ok \/ target[h] \notin records \/ "rootRead" \in Modes)
  /\ (~ok \/ target[h] \in records)
  /\ step' = [step EXCEPT ![h] = IF ok THEN "match" ELSE IF requireReadable THEN "read" ELSE "matchOtherRoot"]
  /\ target' = IF ~ok /\ requireReadable THEN [target EXCEPT ![h] = 0] ELSE target
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, liveChildKill, liveSocketReap, skippedReuse>>

\* Patched visjail_end_confined reports an incomplete enumeration. For one
\* stable child PID, split the mark check, SIGSTOP, second check and SIGKILL.
MatchProcess(h, enumerated) ==
  /\ Sweeping(h)
  /\ step[h] \in {"match", "matchOtherRoot"}
  /\ enumerated \/ "enumeration" \in Modes
  /\ LET t == target[h]
         matches == enumerated /\ RecognizesMark(h, t) /\ HasNativeMark(t)
         other == step[h] = "matchOtherRoot"
     IN step' = [step EXCEPT ![h] =
          IF ~enumerated /\ "ignoreScanError" \notin Modes THEN "scanError"
          ELSE IF matches THEN (IF other THEN "stopOtherRoot" ELSE "stop")
          ELSE (IF other THEN "deleteOtherRoot" ELSE "startSocket")]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

\* Jail.java:390-411 throws before the socket sweep. The host keeps the record
\* and reads the next owner (jail.clj:307-338). Shutdown keeps its own record.
ReturnScanError(h) ==
  /\ Sweeping(h)
  /\ step[h] = "scanError"
  /\ host' = IF host[h] = "ownSweep" THEN [host EXCEPT ![h] = "swept"] ELSE host
  /\ step' = [step EXCEPT ![h] = "read"]
  /\ target' = [target EXCEPT ![h] = 0]
  /\ UNCHANGED <<child, records, sockets, helpers, eligible, examined, callback, retried,
                 liveSockets, noStart, listed, seen, liveChildKill, liveSocketReap, skippedReuse>>

StopProcess(h) ==
  /\ Sweeping(h)
  /\ step[h] \in {"stop", "stopOtherRoot"}
  /\ LET t == target[h] IN
       child' = IF HasNativeMark(t) THEN [child EXCEPT ![t] =
                    IF PreReadyMarked(t) THEN "stoppedPending" ELSE "stopped"] ELSE child
  /\ step' = [step EXCEPT ![h] = IF @ = "stop" THEN "recheck" ELSE "recheckOtherRoot"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

RecheckProcess(h) ==
  /\ Sweeping(h)
  /\ step[h] \in {"recheck", "recheckOtherRoot"}
  /\ LET other == step[h] = "recheckOtherRoot" IN
       step' = [step EXCEPT ![h] =
         IF HasNativeMark(target[h]) THEN (IF other THEN "killOtherRoot" ELSE "kill")
         ELSE (IF other THEN "deleteOtherRoot" ELSE "startSocket")]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

KillProcess(h) ==
  /\ Sweeping(h)
  /\ step[h] \in {"kill", "killOtherRoot"}
  /\ LET t == target[h] IN
       /\ child' = IF HasNativeMark(t) THEN [child EXCEPT ![t] = "ended"] ELSE child
       /\ liveChildKill' = (liveChildKill \/ (h # t /\ IsLive(t) /\ IsMarked(t)))
  /\ step' = [step EXCEPT ![h] = IF @ = "kill" THEN "startSocket" ELSE "deleteOtherRoot"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveSocketReap, skippedReuse>>

\* Pinned SocketDirectory.java:190-229. A timed-out helper can still finish.
StartSocketSweep(h) ==
  /\ Sweeping(h)
  /\ step[h] = "startSocket"
  /\ helpers' = [helpers EXCEPT ![h] = @ \cup {target[h]}]
  /\ step' = [step EXCEPT ![h] = "returnSocket"]
  /\ UNCHANGED <<host, child, records, sockets, eligible, examined, callback,
                 retried, liveSockets, noStart, listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

\* SocketDirectory.java:209-222. The helper lists candidates, then checks LIVE
\* again before deletion. A callback can change LIVE between these steps.
CheckSocket(h, t) ==
  /\ IsLive(h)
  /\ t \in helpers[h] \ examined[h]
  /\ examined' = [examined EXCEPT ![h] = @ \cup {t}]
  /\ eligible' = IF t \in sockets /\ ~(h = t /\ h \in liveSockets)
       THEN [eligible EXCEPT ![h] = @ \cup {t}] ELSE eligible
  /\ UNCHANGED <<host, child, records, sockets, helpers, callback, retried,
                 liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

FinishSocketSweep(h, t, ok) ==
  /\ IsLive(h)
  /\ t \in examined[h]
  /\ (ok \/ "socket" \in Modes)
  /\ helpers' = [helpers EXCEPT ![h] = @ \ {t}]
  /\ examined' = [examined EXCEPT ![h] = @ \ {t}]
  /\ eligible' = [eligible EXCEPT ![h] = @ \ {t}]
  /\ IF ok /\ t \in eligible[h] /\ ~(h = t /\ h \in liveSockets)
       THEN /\ sockets' = sockets \ {t}
            /\ liveSocketReap' = (liveSocketReap \/ (h # t /\ IsLive(t) /\ t \in sockets))
       ELSE UNCHANGED <<sockets, liveSocketReap>>
  /\ UNCHANGED <<host, child, records, callback, retried, liveSockets, noStart,
                 listed, seen, target, step, liveChildKill, skippedReuse>>

ReturnSocketSweep(h) ==
  /\ Sweeping(h)
  /\ step[h] = "returnSocket"
  /\ (target[h] \notin helpers[h] \/ "socketTimeout" \in Modes)
  /\ IF host[h] = "ownSweep"
       THEN /\ host' = [host EXCEPT ![h] = "swept"]
            /\ step' = [step EXCEPT ![h] = "read"]
            /\ target' = [target EXCEPT ![h] = 0]
       ELSE /\ step' = [step EXCEPT ![h] = "delete"]
            /\ UNCHANGED <<host, target>>
  /\ UNCHANGED <<child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:292-323. Verify the recorded root before unlink. An unlink can fail.
RemoveRecord(h, ok, requireReturn, requireClear) ==
  /\ host[h] = "boot"
  /\ target[h] # 0
  /\ requireReturn
  /\ (ok \/ "unlink" \in Modes)
  /\ LET clear == ~requireClear \/ step[h] = "deleteOtherRoot" \/ target[h] \notin sockets
         unlink == ok /\ clear /\ target[h] \in records
         swept == step[h] \in {"delete", "deleteOtherRoot"}
     IN /\ records' = IF unlink THEN records \ {target[h]} ELSE records
        /\ step' = [step EXCEPT ![h] = IF unlink /\ ~swept THEN "unlinkBeforeSweep" ELSE "read"]
  /\ target' = [target EXCEPT ![h] = 0]
  /\ UNCHANGED <<host, child, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, liveChildKill, liveSocketReap, skippedReuse>>

\* server.clj:3027-3034. A sweep does not lock other Vis processes.
FinishBoot(h) ==
  /\ host[h] = "boot"
  /\ step[h] = "read"
  /\ listed[h] \subseteq seen[h]
  /\ host' = [host EXCEPT ![h] = "ready"]
  /\ UNCHANGED <<child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* A failed startup claim skips that scan. The gateway can continue, but
\* confined spawn must claim first (server.clj:3027-3034; jail.clj:724-737).
SpawnClaim(h) ==
  /\ host[h] = "ready" /\ h \notin records
  /\ records' = records \cup {h}
  /\ UNCHANGED <<host, child, sockets, helpers, eligible, examined, callback, retried,
                 liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:724-737; pinned Jail.java:201-216. The directory exists before fork.
MakeSocket(h, requireRecord) ==
  /\ h # 3
  /\ host[h] \in {"ready", "closing", "ownSweep", "swept"}
  /\ child[h] = "unused"
  /\ (h \in records \/ ~requireRecord)
  /\ child' = [child EXCEPT ![h] = "socket"]
  /\ sockets' = sockets \cup {h}
  /\ liveSockets' = liveSockets \cup {h}
  /\ UNCHANGED <<host, records, helpers, eligible, examined, callback, retried, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* vis-jail visjail.c:284-288,337-348,374-396. On confined macOS,
\* fork, install the mark, check the parent, then write ready. The model
\* allows interruption before or after marking, but not during admission.
Fork(h) ==
  /\ IsLive(h)
  /\ child[h] = "socket"
  /\ child' = [child EXCEPT ![h] = "preReady"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

InstallMark(h) ==
  /\ child[h] = "preReady"
  /\ child' = [child EXCEPT ![h] = "markedPending"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

ChildReady(h, sameParent, hasMark) ==
  /\ child[h] \in {"preReady", "markedPending"}
  /\ sameParent /\ hasMark
  /\ child' = [child EXCEPT ![h] = IF @ = "markedPending" THEN "marked" ELSE "readyUnmarked"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets,
                 noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

ParentLost(h) ==
  /\ ~IsLive(h)
  /\ child[h] = "markedPending"
  /\ child' = [child EXCEPT ![h] = "ended"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets,
                 noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* server.clj:3114-3123; jail.clj:340-347. A host shutdown sweep keeps its record.
BeginStop(h) ==
  /\ host[h] = "ready"
  /\ host' = [host EXCEPT ![h] = "closing"]
  /\ UNCHANGED <<child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

SweepOwn(h) ==
  /\ host[h] = "closing"
  /\ host' = [host EXCEPT ![h] = "ownSweep"]
  /\ target' = [target EXCEPT ![h] = h]
  /\ step' = [step EXCEPT ![h] = "match"]
  /\ UNCHANGED <<child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets,
                 noStart, listed, seen, liveChildKill, liveSocketReap, skippedReuse>>

\* A running child can also exit on its own, including between match and stop.
ExitChild(h) ==
  /\ child[h] = "marked"
  /\ child' = [child EXCEPT ![h] = "ended"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback,
                 retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* Pinned Jail.java:211; SocketDirectory.java:108-124,136-149. Exit starts
\* a daemon delete. The path remains in Java LIVE until the attempt returns.
StartCallback(h) ==
  /\ IsLive(h)
  /\ child[h] = "ended"
  /\ h \in liveSockets \ callback
  /\ callback' = callback \cup {h}
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, retried, liveSockets,
                 noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

RetryCallback(h) ==
  /\ "socket" \in Modes
  /\ h \in callback \ retried
  /\ retried' = retried \cup {h}
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, liveSockets,
                 noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

FinishCallback(h, ok) ==
  /\ h \in callback
  /\ (ok \/ h \in retried)
  /\ callback' = callback \ {h}
  /\ retried' = retried \ {h}
  /\ liveSockets' = liveSockets \ {h}
  /\ sockets' = IF ok THEN sockets \ {h} ELSE sockets
  /\ UNCHANGED <<host, child, records, helpers, eligible, examined, noStart, listed, seen, target,
                 step, liveChildKill, liveSocketReap, skippedReuse>>

\* A crash loses the scan cursor. A later host reads the durable record again.
EndHost(h) ==
  /\ IsLive(h)
  /\ host' = [host EXCEPT ![h] = "dead"]
  /\ step' = [step EXCEPT ![h] = "list"]
  /\ target' = [target EXCEPT ![h] = 0]
  /\ listed' = [listed EXCEPT ![h] = {}]
  /\ seen' = [seen EXCEPT ![h] = {}]
  /\ helpers' = [helpers EXCEPT ![h] = {}]
  /\ eligible' = [eligible EXCEPT ![h] = {}]
  /\ examined' = [examined EXCEPT ![h] = {}]
  /\ callback' = callback \ {h}
  /\ retried' = retried \ {h}
  /\ liveSockets' = liveSockets \ {h}
  /\ UNCHANGED <<child, records, sockets, noStart, liveChildKill, liveSocketReap, skippedReuse>>

Idle == /\ \A h \in Hosts : host[h] # "boot"
        /\ UNCHANGED vars

Next == Idle \/ LoseStartMetadata \/ \E h \in Hosts :
  (\E written \in BOOLEAN : Claim(h, written)) \/ ListRecords(h) \/
  (\E t \in Hosts : ReadLiveRecord(h, t) \/ ReadDeadRecord(h, t) \/ CheckSocket(h, t) \/
     (\E ok \in BOOLEAN : FinishSocketSweep(h, t, ok))) \/
  (\E ok \in BOOLEAN : ReadRoot(h, ok, TRUE) \/ RemoveRecord(h, ok, step[h] \in {"delete", "deleteOtherRoot"}, TRUE) \/ FinishCallback(h, ok)) \/
  (\E enumerated \in BOOLEAN : MatchProcess(h, enumerated)) \/ StopProcess(h) \/ RecheckProcess(h) \/ KillProcess(h) \/
  ReturnScanError(h) \/ StartSocketSweep(h) \/ ReturnSocketSweep(h) \/
  FinishBoot(h) \/ SpawnClaim(h) \/ MakeSocket(h, FALSE) \/ Fork(h) \/ InstallMark(h) \/ ChildReady(h, IsLive(h), child[h] = "markedPending") \/ ParentLost(h) \/
  BeginStop(h) \/ SweepOwn(h) \/ ExitChild(h) \/ StartCallback(h) \/ RetryCallback(h) \/ EndHost(h)

TypeOK ==
  /\ host \in [Hosts -> {"new", "boot", "ready", "closing", "ownSweep", "swept", "dead"}]
  /\ child \in [Hosts -> {"unused", "socket", "preReady", "markedPending", "stoppedPending", "readyUnmarked", "marked", "stopped", "ended"}]
  /\ records \subseteq Hosts
  /\ sockets \subseteq Hosts
  /\ helpers \in [Hosts -> SUBSET Hosts]
  /\ eligible \in [Hosts -> SUBSET Hosts]
  /\ examined \in [Hosts -> SUBSET Hosts]
  /\ \A h \in Hosts : eligible[h] \subseteq examined[h] /\ examined[h] \subseteq helpers[h]
  /\ callback \subseteq Hosts
  /\ retried \subseteq callback
  /\ liveSockets \subseteq Hosts
  /\ noStart \in BOOLEAN
  /\ listed \in [Hosts -> SUBSET Hosts]
  /\ seen \in [Hosts -> SUBSET Hosts]
  /\ target \in [Hosts -> Hosts \cup {0}]
  /\ step \in [Hosts -> {"list", "read", "readRoot", "match", "matchOtherRoot",
      "scanError", "stop", "stopOtherRoot", "recheck", "recheckOtherRoot", "kill", "killOtherRoot",
      "startSocket", "returnSocket", "delete", "deleteOtherRoot", "unlinkBeforeSweep"}]
  /\ liveChildKill \in BOOLEAN
  /\ liveSocketReap \in BOOLEAN
  /\ skippedReuse \in BOOLEAN

NoLiveOwnerChildKill == ~liveChildKill
NoLiveOwnerReap == NoLiveOwnerChildKill /\ ~liveSocketReap
NoSkipOrphanOnReuse == ~skippedReuse
SweepBeforeUnlink == \A h \in Hosts : step[h] # "unlinkBeforeSweep"
NoReadyWithoutMark == \A h \in Hosts : child[h] # "readyUnmarked"
NoLostDiscovery == \A h \in Hosts : HasResources(h) => h \in records
====
