---- MODULE SnapshotForkLifecycle_SaveWithoutDisposedLock ----
EXTENDS SnapshotForkLifecycle_DisposedSave

MutationNext == Stage \/ DisposeIf(TRUE) \/ CheckLive(~disposed) \/ Commit \/ Refuse \/ UNCHANGED vars
====
