---- MODULE JailArtifact_NoRequiredClaim ----
EXTENDS JailArtifact

MutantNext == BaselineNext \/ (OldClaim(FALSE, FALSE) /\ UNCHANGED s)
====
