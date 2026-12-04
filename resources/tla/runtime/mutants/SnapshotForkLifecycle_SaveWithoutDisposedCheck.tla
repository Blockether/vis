---- MODULE SnapshotForkLifecycle_SaveWithoutDisposedCheck ----
EXTENDS SnapshotForkLifecycle_DisposedSave

MutationNext == Stage \/ Dispose \/ CheckLive(TRUE) \/ Commit \/ Refuse \/ UNCHANGED vars
====
