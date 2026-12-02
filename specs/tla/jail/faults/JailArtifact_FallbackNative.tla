---- MODULE JailArtifact_FallbackNative ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ SettleFailedLaunch("native-failure", "fallback", TRUE)
       /\ UNCHANGED b
====
