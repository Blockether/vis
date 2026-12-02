---- MODULE SandboxPersistence_GenerationFence ----
VARIABLES WorkerGeneration, selected
vars == <<WorkerGeneration, selected>>

\* session/checkpoint.clj:213-226. Only the generation differs. The catalog
\* and caller still hold the same owner, epoch, session and expected revision.
\* python/env.clj:2553-2561,2626-2627. The generation argument comes from the
\* context passed to checkpoint-session-turn!, not from the owner's receipt.
OwnerGeneration == 1
Init == /\ WorkerGeneration \in {1, 2}
        /\ selected = "old"
GenerationMatches == WorkerGeneration = OwnerGeneration
PublishIf(matches) == /\ selected = "old" /\ matches
                      /\ selected' = "new"
                      /\ UNCHANGED WorkerGeneration
Next == PublishIf(GenerationMatches) \/ UNCHANGED vars
OnlyMatchingGenerationPublishes == selected = "new" => GenerationMatches
====
