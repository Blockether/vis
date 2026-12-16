---- MODULE SessionBlock_ignoreScopeDeadline ----
EXTENDS SessionBlock

MutationNext == Next \/ ScopeExitWith(TRUE, FALSE)
====
