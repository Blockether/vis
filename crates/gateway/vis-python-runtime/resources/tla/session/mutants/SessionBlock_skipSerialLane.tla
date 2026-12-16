---- MODULE SessionBlock_skipSerialLane ----
EXTENDS SessionBlock

MutationNext == Next \/ (RunLaneOpWith(TRUE))
====
