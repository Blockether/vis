---- MODULE BlockExecution_StopWithoutEvidence ----
EXTENDS BlockExecution

MutantNext == EvidenceWith(TRUE, FALSE, "json")
====
