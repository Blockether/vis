---- MODULE JailArtifact_CollectRollback ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ \E d \in Digests : Collect(d, d # s.selection, TRUE, ~Claimed(d))
       /\ UNCHANGED b
====
