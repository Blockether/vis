---- MODULE JailArtifact_UnsupportedField ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ \E g \in Hosts, f \in Fields : ManagedLaunch(g, f, ExactReceipt(g), TRUE, f \in Fields)
       /\ UNCHANGED b
====
