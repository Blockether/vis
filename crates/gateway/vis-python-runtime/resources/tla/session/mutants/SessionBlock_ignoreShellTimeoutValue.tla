---- MODULE SessionBlock_ignoreShellTimeoutValue ----
EXTENDS SessionBlock

MutationNext == Next \/ (RequestWith(s.block, FALSE, TRUE, TRUE))
====
