---- MODULE JailArtifact_CollectClaimed ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ \E d \in Digests : Collect(d, d # s.selection, d # s.backup, TRUE)
       /\ UNCHANGED b
====
