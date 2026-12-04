---- MODULE SandboxPersistence_NoGenerationFence ----
EXTENDS SandboxPersistence_GenerationFence

MutationNext == PublishIf(TRUE) \/ UNCHANGED vars
====
