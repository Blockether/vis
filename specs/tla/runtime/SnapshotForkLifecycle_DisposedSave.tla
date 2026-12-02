---- MODULE SnapshotForkLifecycle_DisposedSave ----
VARIABLES phase, disposed, publishedDisposed
vars == <<phase, disposed, publishedDisposed>>

\* session/checkpoint.clj:226-244. The catalog lock covers capture through
\* publication. This case holds the owner and terminal gate current and the
\* catalog open. Disposal uses a separate host atom, not that lock
\* (python/env.clj:1570-1573,1601-1617,2626-2627).
Init == /\ phase = "admitted" /\ disposed = FALSE /\ publishedDisposed = FALSE
Stage == /\ phase = "admitted" /\ ~disposed
         /\ phase' = "staged"
         /\ UNCHANGED <<disposed, publishedDisposed>>
Dispose == /\ ~disposed
           /\ disposed' = TRUE
           /\ UNCHANGED <<phase, publishedDisposed>>
CommitIf(live) == /\ phase = "staged" /\ live
                  /\ phase' = "published" /\ publishedDisposed' = disposed
                  /\ UNCHANGED disposed
Refuse == /\ phase \in {"admitted", "staged"} /\ disposed
          /\ phase' = "refused"
          /\ UNCHANGED <<disposed, publishedDisposed>>
Next == Stage \/ Dispose \/ CommitIf(~disposed) \/ Refuse \/ UNCHANGED vars
NoPublishFromDisposedContext == ~publishedDisposed
====
