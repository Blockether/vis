---- MODULE JailArtifact_Fallback ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ SettleFailedLaunch("missing-provider", "fallback", TRUE)
       /\ UNCHANGED b
====
