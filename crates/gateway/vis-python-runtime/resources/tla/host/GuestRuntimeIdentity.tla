---- MODULE GuestRuntimeIdentity ----
\* The identity of this runtime for the Vis host models. The host models name two
\* abstract runtime slots. This runtime takes slot A. Slot B stands for one other
\* runtime of the same host.
GuestA == "python"
GuestB == "peer"
GuestIds == {GuestA, GuestB}

\* The revision stands for an immutable artifact revision, not a worker ID.
GuestPin(runtime, revision) == <<runtime, revision>>
\* package/session/vis-runtime.json session.state.format_id.
GuestFormat(runtime) == IF runtime = GuestA THEN "vis-python-package" ELSE "peer-format"
OtherGuest(runtime) == IF runtime = GuestA THEN GuestB ELSE GuestA
\* A session without a runtime ID gets this runtime.
DefaultGuest == GuestA
\* The host audits the policy of this runtime over RPC before a block.
AuditsPolicyOverRpc(runtime) == runtime = GuestA
\* The host saves the state of this runtime after a completed guest error.
CapturesGuestError(runtime) == runtime = GuestA
====
