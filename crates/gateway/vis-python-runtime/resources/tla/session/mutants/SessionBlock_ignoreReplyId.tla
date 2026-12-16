---- MODULE SessionBlock_ignoreReplyId ----
EXTENDS SessionBlock

MutationNext == Next \/ (ReceiveWith(3 - s.block, "value", TRUE))
====
