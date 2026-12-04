---- MODULE GuestRuntimeIdentity ----
GuestA == "guest-a"
GuestB == "guest-b"
GuestIds == {GuestA, GuestB}

\* The revision stands for an immutable artifact revision, not a worker ID.
GuestPin(runtime, revision) == <<runtime, revision>>
GuestFormat(runtime) == IF runtime = GuestA THEN "format-a" ELSE "format-b"
OtherGuest(runtime) == IF runtime = GuestA THEN GuestB ELSE GuestA
DefaultGuest == GuestA
AuditsPolicyOverRpc(runtime) == runtime = GuestA
CapturesGuestError(runtime) == runtime = GuestA
====
