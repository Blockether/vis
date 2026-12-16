---- MODULE RuntimeHostReplyRetry_ignoreRetryInterrupt ----
EXTENDS RuntimeHostReplyRetry

MutationNext == Next \/ ContinueRetryWith(TRUE)
====
