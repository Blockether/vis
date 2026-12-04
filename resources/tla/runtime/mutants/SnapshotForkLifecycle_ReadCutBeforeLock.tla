---- MODULE SnapshotForkLifecycle_ReadCutBeforeLock ----
EXTENDS SnapshotForkLifecycle_PruneWait

\* The old prune reads the turn list before it waits for the snapshot lock.
StaleNext == QueuePrune(cut) \/ AdmitTurn \/ LockPrune(readCut) \/ PublishPrune \/ UNCHANGED vars
====
