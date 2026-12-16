---- MODULE SessionBlock_ignoreRequestBlock ----
EXTENDS SessionBlock

MutationNext == Next \/ (RequestWith(0, TRUE, TRUE, TRUE))
====
