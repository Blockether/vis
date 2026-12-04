---- MODULE BlockExecution_TimeoutWithoutRollback ----
EXTENDS BlockExecution

FaultNext == RollbackWith(FALSE)
====
