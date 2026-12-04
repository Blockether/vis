---- MODULE SandboxGrantEpoch_AckBySession ----
EXTENDS SandboxGrantEpoch

MutantNext == OtherNext \/ Release \/ Acknowledge(TRUE) \/ EnterBlock \/ OtherProgress
====
