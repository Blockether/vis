---- MODULE JailArtifact_NoDigest ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ PublishArtifact(TRUE)
       /\ UNCHANGED b
====
