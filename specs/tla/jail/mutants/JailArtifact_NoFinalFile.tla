---- MODULE JailArtifact_NoFinalFile ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ColdNext
    \/ /\ \E w \in Callers : CheckFile(w, FALSE)
       /\ UNCHANGED s
====
