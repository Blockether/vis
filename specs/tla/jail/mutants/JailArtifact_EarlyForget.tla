---- MODULE JailArtifact_EarlyForget ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ ForgetOld(TRUE)
       /\ UNCHANGED b
====
