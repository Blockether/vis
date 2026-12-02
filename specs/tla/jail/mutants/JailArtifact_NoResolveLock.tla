---- MODULE JailArtifact_NoResolveLock ----
EXTENDS JailArtifact

MutantNext == BaselineNext \/ (OldResolve(TRUE) /\ UNCHANGED s)
====
