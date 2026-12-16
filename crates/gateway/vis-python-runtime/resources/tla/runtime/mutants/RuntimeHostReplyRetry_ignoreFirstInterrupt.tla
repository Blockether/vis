---- MODULE RuntimeHostReplyRetry_ignoreFirstInterrupt ----
EXTENDS RuntimeHostReplyRetry

MutationNext == Next \/ ContinueFirstWith(TRUE)
====
