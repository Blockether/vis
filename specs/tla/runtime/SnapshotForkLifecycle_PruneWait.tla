---- MODULE SnapshotForkLifecycle_PruneWait ----
EXTENDS Naturals
VARIABLES phase, cut, readCut, lockedCut, refs
vars == <<phase, cut, readCut, lockedCut, refs>>

\* python/env.clj:2645-2685. Two turns have checkpoints. A third turn can
\* start without the snapshot lock and has no checkpoint yet. Keep one turn
\* and the newest checkpoint before it.
Checkpoints == {1, 2}
Kept(k) == {i \in Checkpoints : k - 1 <= i /\ i <= k}

Init ==
  /\ phase = "new"
  /\ cut = 2 /\ readCut = 0 /\ lockedCut = 0
  /\ refs = Checkpoints

QueuePrune(k) ==
  /\ phase = "new"
  /\ phase' = "waiting" /\ readCut' = k
  /\ UNCHANGED <<cut, lockedCut, refs>>

AdmitTurn ==
  /\ cut = 2 /\ cut' = 3
  /\ UNCHANGED <<phase, readCut, lockedCut, refs>>

LockPrune(k) ==
  /\ phase = "waiting"
  /\ phase' = "locked" /\ readCut' = k /\ lockedCut' = cut
  /\ UNCHANGED <<cut, refs>>

PublishPrune ==
  /\ phase = "locked"
  /\ phase' = "done" /\ refs' = Kept(readCut)
  /\ UNCHANGED <<cut, readCut, lockedCut>>

Next == QueuePrune(0) \/ AdmitTurn \/ LockPrune(cut) \/ PublishPrune \/ UNCHANGED vars

PruneUsesLockedTurnList == phase = "done" => refs = Kept(lockedCut)
====
