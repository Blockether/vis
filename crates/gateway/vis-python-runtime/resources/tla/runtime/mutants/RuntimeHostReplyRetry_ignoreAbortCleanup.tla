---- MODULE RuntimeHostReplyRetry_ignoreAbortCleanup ----
EXTENDS RuntimeHostReplyRetry

MutationNext == Next \/ AbortWith(FALSE)
====
