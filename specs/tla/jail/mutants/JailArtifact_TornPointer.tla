---- MODULE JailArtifact_TornPointer ----
EXTENDS JailArtifact

\* Publish selection without storing the old selection as rollback.
MutantNext == ProposedNext \/ (CommitPointer(s.backup) /\ UNCHANGED b)
====
