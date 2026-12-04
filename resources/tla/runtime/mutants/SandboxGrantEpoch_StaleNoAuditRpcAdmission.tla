---- MODULE SandboxGrantEpoch_StaleNoAuditRpcAdmission ----
EXTENDS SandboxGrantEpoch

MutantNext == OtherNext \/ Release \/ Ack \/ OtherProgress \/ EnterIf(TRUE)
====
