---- MODULE SessionBlock_ignoreCancelResult ----
EXTENDS SessionBlock

MutationNext == Next \/ (FinishWith("ok", FALSE))
====
