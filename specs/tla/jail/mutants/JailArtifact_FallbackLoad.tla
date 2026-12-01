---- MODULE JailArtifact_FallbackLoad ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ SettleFailedLaunch("failed-load", "fallback", TRUE)
       /\ UNCHANGED b
====
