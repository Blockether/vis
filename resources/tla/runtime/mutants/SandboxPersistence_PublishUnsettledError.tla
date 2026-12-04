---- MODULE SandboxPersistence_PublishUnsettledError ----
EXTENDS SandboxPersistence

MutantNext == /\ UNCHANGED <<scenario, LegacyVars>>
              /\ (CommonProposalNext \/ ReadProposal \/
                  PublishWith(Authority, ~p.cancelled /\ (EligibleOutcome \/
                              (GuestError /\ CapturesGuestError(RuntimeId)))))
====
