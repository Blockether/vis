---- MODULE SessionBlock_ignoreQueuedCancel ----
EXTENDS SessionBlock

MutationNext == Next \/ (BeginWith(FALSE))
====
