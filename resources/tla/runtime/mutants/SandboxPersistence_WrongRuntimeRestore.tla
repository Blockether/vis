---- MODULE SandboxPersistence_WrongRuntimeRestore ----
EXTENDS SandboxPersistence

MutantNext == /\ UNCHANGED <<scenario, LegacyVars>>
              /\ (CommonProposalNext \/ PublishProposal \/ ReadIf(FALSE))
====
