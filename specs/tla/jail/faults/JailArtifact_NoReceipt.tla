---- MODULE JailArtifact_NoReceipt ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ \E g \in Hosts, f \in Fields : ManagedLaunch(g, f, TRUE, ProfileAllows(f), f \in Fields)
       /\ UNCHANGED b
====
