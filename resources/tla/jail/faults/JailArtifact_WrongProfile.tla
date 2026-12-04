---- MODULE JailArtifact_WrongProfile ----
EXTENDS JailArtifact

\* Remove one guard. Keep all other steps.
MutantNext ==
    \/ ProposedNext
    \/ /\ \E g \in Hosts, f \in Fields :
          ManagedLaunch(g, f,
              \E k \in s.receipts : k[1] = s.pin[g] /\ k[2] = s.host[1],
              ProfileAllows(f), f \in Fields)
       /\ UNCHANGED b
====
