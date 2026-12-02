---- MODULE JailArtifact_NoSweepLock ----
EXTENDS JailArtifact

MutantNext == BaselineNext \/ (JudgeOld(TRUE) /\ UNCHANGED s)
====
