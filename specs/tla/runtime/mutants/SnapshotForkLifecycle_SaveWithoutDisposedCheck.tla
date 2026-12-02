---- MODULE SnapshotForkLifecycle_SaveWithoutDisposedCheck ----
EXTENDS SnapshotForkLifecycle_DisposedSave

MutationNext == Stage \/ Dispose \/ CommitIf(TRUE) \/ Refuse \/ UNCHANGED vars
====
