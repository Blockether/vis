---- MODULE RuntimeHostReplyRetry_ignorePendingReply ----
EXTENDS RuntimeHostReplyRetry

MutationNext == Next \/ UpcallWith(FALSE)
====
