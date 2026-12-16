---- MODULE SessionBlock_ignoreCancelTarget ----
EXTENDS SessionBlock

MutationNext == Next \/ (Running /\ CancelWith(3, TRUE))
====
