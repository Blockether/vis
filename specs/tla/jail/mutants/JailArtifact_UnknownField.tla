---- MODULE JailArtifact_UnknownField ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ \E g \in Hosts, f \in InputKeys : ManagedLaunch(g, f, ExactReceipt(g), ProfileAllows(f), TRUE)
       /\ UNCHANGED b
====
