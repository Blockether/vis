---- MODULE SnapshotForkLifecycle_DisposedSave ----
VARIABLES phase, disposed, publishedDisposed
vars == <<phase, disposed, publishedDisposed>>

\* session/checkpoint.clj:226-249. The catalog lock covers capture through
\* publication. The owner and terminal gate stay current. The context disposal
\* lock covers CheckLive through Commit, but not Stage or Refuse
\* (python/env.clj:1607-1608,2627-2630).
Init == /\ phase = "admitted" /\ disposed = FALSE /\ publishedDisposed = FALSE
Stage == /\ phase = "admitted" /\ ~disposed
         /\ phase' = "staged"
         /\ UNCHANGED <<disposed, publishedDisposed>>
DisposeIf(allowed) == /\ ~disposed /\ allowed
                     /\ disposed' = TRUE
                     /\ UNCHANGED <<phase, publishedDisposed>>
Dispose == DisposeIf(phase /= "checked")
CheckLive(live) == /\ phase = "staged" /\ live
                   /\ phase' = "checked"
                   /\ UNCHANGED <<disposed, publishedDisposed>>
Commit == /\ phase = "checked"
          /\ phase' = "published" /\ publishedDisposed' = disposed
          /\ UNCHANGED disposed
Refuse == /\ phase \in {"admitted", "staged"} /\ disposed
          /\ phase' = "refused"
          /\ UNCHANGED <<disposed, publishedDisposed>>
Next == Stage \/ Dispose \/ CheckLive(~disposed) \/ Commit \/ Refuse \/ UNCHANGED vars
NoPublishFromDisposedContext == ~publishedDisposed
====
