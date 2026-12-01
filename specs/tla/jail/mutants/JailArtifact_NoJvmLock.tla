---- MODULE JailArtifact_NoJvmLock ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ColdNext
    \/ /\ \E w \in Callers : LockAndRecheck(w, TRUE)
       /\ UNCHANGED s
====
