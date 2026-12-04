---- MODULE JailArtifact_NoJvmLock ----
EXTENDS JailArtifact

MutantNext == BaselineStep(FALSE, TRUE, TRUE, TRUE)
====
