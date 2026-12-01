---- MODULE JailOwnerReap ----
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
HasResources(h) == IsMarked(h) \/ h \in sockets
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

\* jail.clj:246-280; server.clj:2924-2932. claim-owner! caches even if write fails.
\* Host 1 has the old provider; 2 and 3 have a newer reader. Host 3 reuses PID 1.
Claim(h) ==
  /\ host[h] = "new"
  /\ (h # 3 \/ host[1] = "dead")
  /\ host' = [host EXCEPT ![h] = "boot"]
  /\ records' = IF "write" \in Modes /\ h = 1 THEN records ELSE records \cup {h}
  /\ UNCHANGED <<child, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:249-257. Claim has already recorded a start time.
LoseStartMetadata ==
  /\ "noStart" \in Modes
  /\ IsLive(1)
  /\ ~noStart
  /\ noStart' = TRUE
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback,
                 retried, liveSockets, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:305-318. Save the list before the first liveness read.
ListRecords(h) ==
  /\ host[h] = "boot"
  /\ step[h] = "list"
  /\ listed' = [listed EXCEPT ![h] = records]
  /\ step' = [step EXCEPT ![h] = "read"]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

CanRead(h, t) ==
  /\ host[h] = "boot"
  /\ step[h] = "read"
  /\ t \in listed[h] \ seen[h]

\* jail.clj:308-313. Check each listed record once. Two hosts can read one record.
ReadLiveRecord(h, t) ==
  /\ CanRead(h, t)
  /\ ReportsLive(t)
  /\ seen' = [seen EXCEPT ![h] = @ \cup {t}]
  /\ skippedReuse' = (skippedReuse \/ (~IsLive(t) /\ HasReplacement(t) /\ HasResources(t)))
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, target, step, liveChildKill, liveSocketReap>>

ReadDeadRecord(h, t) ==
  /\ CanRead(h, t)
  /\ ~ReportsLive(t)
  /\ seen' = [seen EXCEPT ![h] = @ \cup {t}]
  /\ step' = [step EXCEPT ![h] = "readRoot"]
  /\ target' = [target EXCEPT ![h] = t]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:294-313. Read the recorded socket root before the native call.
\* This profile has a non-default directory. A failed read falls back to /tmp.
ReadRoot(h, ok) ==
  /\ host[h] = "boot"
  /\ step[h] = "readRoot"
  /\ (ok \/ target[h] \notin records \/ "rootRead" \in Modes)
  /\ (~ok \/ target[h] \in records)
  /\ step' = [step EXCEPT ![h] = IF ok THEN "match" ELSE "matchOtherRoot"]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

\* Pinned visjail.c:543-575. For one stable child PID, split the first mark
\* check, SIGSTOP, second mark check and SIGKILL. A second sweep can intervene.
MatchProcess(h) ==
  /\ Sweeping(h)
  /\ step[h] \in {"match", "matchOtherRoot"}
  /\ LET t == target[h]
         matches == RecognizesMark(h, t) /\ IsMarked(t)
         other == step[h] = "matchOtherRoot"
     IN step' = [step EXCEPT ![h] =
          IF matches THEN (IF other THEN "stopOtherRoot" ELSE "stop")
          ELSE (IF other THEN "returnSocket" ELSE "startSocket")]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

StopProcess(h) ==
  /\ Sweeping(h)
  /\ step[h] \in {"stop", "stopOtherRoot"}
  /\ LET t == target[h] IN
       child' = IF IsMarked(t) THEN [child EXCEPT ![t] = "stopped"] ELSE child
  /\ step' = [step EXCEPT ![h] = IF @ = "stop" THEN "recheck" ELSE "recheckOtherRoot"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

RecheckProcess(h) ==
  /\ Sweeping(h)
  /\ step[h] \in {"recheck", "recheckOtherRoot"}
  /\ LET other == step[h] = "recheckOtherRoot" IN
       step' = [step EXCEPT ![h] =
         IF IsMarked(target[h]) THEN (IF other THEN "killOtherRoot" ELSE "kill")
         ELSE (IF other THEN "returnSocket" ELSE "startSocket")]
  /\ UNCHANGED <<host, child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, target, liveChildKill, liveSocketReap, skippedReuse>>

KillProcess(h) ==
  /\ Sweeping(h)
  /\ step[h] \in {"kill", "killOtherRoot"}
  /\ LET t == target[h] IN
       /\ child' = IF IsMarked(t) THEN [child EXCEPT ![t] = "ended"] ELSE child
       /\ liveChildKill' = (liveChildKill \/ (h # t /\ IsLive(t) /\ IsMarked(t)))
  /\ step' = [step EXCEPT ![h] = IF @ = "kill" THEN "startSocket" ELSE "returnSocket"]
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

\* jail.clj:311-315. java.io.File.delete can return false. The caller ignores it.
RemoveRecord(h, ok) ==
  /\ host[h] = "boot"
  /\ target[h] # 0
  /\ step[h] = "delete"
  /\ (ok \/ "unlink" \in Modes)
  /\ records' = IF ok THEN records \ {target[h]} ELSE records
  /\ step' = [step EXCEPT ![h] = "read"]
  /\ target' = [target EXCEPT ![h] = 0]
  /\ UNCHANGED <<host, child, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart,
                 listed, seen, liveChildKill, liveSocketReap, skippedReuse>>

\* server.clj:2924-2956. A sweep does not lock other Vis processes.
FinishBoot(h) ==
  /\ host[h] = "boot"
  /\ step[h] = "read"
  /\ listed[h] \subseteq seen[h]
  /\ host' = [host EXCEPT ![h] = "ready"]
  /\ UNCHANGED <<child, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* jail.clj:697-708; pinned Jail.java:201-215. The directory exists before fork.
MakeSocket(h) ==
  /\ h # 3
  /\ host[h] \in {"ready", "closing", "ownSweep", "swept"}
  /\ child[h] = "unused"
  /\ child' = [child EXCEPT ![h] = "socket"]
  /\ sockets' = sockets \cup {h}
  /\ liveSockets' = liveSockets \cup {h}
  /\ UNCHANGED <<host, records, helpers, eligible, examined, callback, retried, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* Pinned native/visjail/visjail.c:309-324,350-367. The child writes ready before
\* it installs the Seatbelt mark. A child after Fork still needs the ready write.
Fork(h) ==
  /\ IsLive(h)
  /\ child[h] = "socket"
  /\ child' = [child EXCEPT ![h] = IF "splitMark" \in Modes THEN "preReady" ELSE "marked"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

ChildReady(h) ==
  /\ IsLive(h)
  /\ child[h] = "preReady"
  /\ child' = [child EXCEPT ![h] = "forked"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets,
                 noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

InstallMark(h) ==
  /\ child[h] = "forked"
  /\ child' = [child EXCEPT ![h] = "marked"]
  /\ UNCHANGED <<host, records, sockets, helpers, eligible, examined, callback, retried, liveSockets, noStart, listed, seen, target, step, liveChildKill, liveSocketReap, skippedReuse>>

\* server.clj:3013-3018; jail.clj:320-327. A host shutdown sweep keeps its record.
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

\* Pinned Jail.java:210; SocketDirectory.java:108-124,136-149. Exit starts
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
  Claim(h) \/ ListRecords(h) \/
  (\E t \in Hosts : ReadLiveRecord(h, t) \/ ReadDeadRecord(h, t) \/ CheckSocket(h, t) \/
     (\E ok \in BOOLEAN : FinishSocketSweep(h, t, ok))) \/
  (\E ok \in BOOLEAN : ReadRoot(h, ok) \/ RemoveRecord(h, ok) \/ FinishCallback(h, ok)) \/
  MatchProcess(h) \/ StopProcess(h) \/ RecheckProcess(h) \/ KillProcess(h) \/
  StartSocketSweep(h) \/ ReturnSocketSweep(h) \/
  FinishBoot(h) \/ MakeSocket(h) \/ Fork(h) \/ ChildReady(h) \/ InstallMark(h) \/
  BeginStop(h) \/ SweepOwn(h) \/ ExitChild(h) \/ StartCallback(h) \/ RetryCallback(h) \/ EndHost(h)

TypeOK ==
  /\ host \in [Hosts -> {"new", "boot", "ready", "closing", "ownSweep", "swept", "dead"}]
  /\ child \in [Hosts -> {"unused", "socket", "preReady", "forked", "marked", "stopped", "ended"}]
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
      "stop", "stopOtherRoot", "recheck", "recheckOtherRoot", "kill", "killOtherRoot",
      "startSocket", "returnSocket", "delete"}]
  /\ liveChildKill \in BOOLEAN
  /\ liveSocketReap \in BOOLEAN
  /\ skippedReuse \in BOOLEAN

NoLiveOwnerChildKill == ~liveChildKill
NoLiveOwnerReap == NoLiveOwnerChildKill /\ ~liveSocketReap
NoSkipOrphanOnReuse == ~skippedReuse
NoLostDiscovery == \A h \in Hosts : HasResources(h) => h \in records
====
