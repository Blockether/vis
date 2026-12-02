---- MODULE ExtensionReload_DisposalWithoutPublicationLock ----
EXTENDS ExtensionReload

MutationNext == Step \/ DisposeIf(TRUE) \/ Done
====
