---- MODULE SandboxPersistence_PublishCancelledError ----
EXTENDS SandboxPersistence

MutantNext == /\ UNCHANGED <<scenario, LegacyVars>>
              /\ (CommonProposalNext \/ PublishWith(Authority, ~DiscardOutcome) \/ ReadProposal)
====
