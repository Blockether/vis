---- MODULE SandboxPersistence_LateWorkerCheckpoint ----
EXTENDS SandboxPersistence

MutantNext == /\ UNCHANGED <<scenario, LegacyVars>>
              /\ (CommonProposalNext \/ PublishIf(AuthorityExceptWorker) \/ ReadProposal)
====
