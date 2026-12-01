---- MODULE SandboxGrantEpoch_ReleaseBySession ----
EXTENDS SandboxGrantEpoch

MutantNext == OtherNext \/ ReleaseOwner1(TRUE) \/ Progress
====
