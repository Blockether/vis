---- MODULE JailArtifact_CollectSelected ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ \E d \in Digests : Collect(d, TRUE, d # s.backup, ~Claimed(d))
       /\ UNCHANGED b
====
