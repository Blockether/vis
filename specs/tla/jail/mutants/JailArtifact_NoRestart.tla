---- MODULE JailArtifact_NoRestart ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ BeginLoad(TRUE)
       /\ UNCHANGED b
====
