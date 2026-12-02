---- MODULE SandboxGrantEpoch_StaleBabashkaAdmission ----
EXTENDS SandboxGrantEpoch

MutantNext == OtherNext \/ Release \/ Ack \/ OtherProgress \/ EnterIf(TRUE)
====
