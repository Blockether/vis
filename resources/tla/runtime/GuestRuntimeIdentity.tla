---- MODULE GuestRuntimeIdentity ----
GuestIds == {"python", "babashka"}

\* The number stands for an immutable artifact revision, not a worker ID.
GuestPin(runtime, revision) == <<runtime, revision>>
GuestFormat(runtime) == IF runtime = "python" THEN "vis-python" ELSE "vis-babashka-edn"
OtherGuest(runtime) == IF runtime = "python" THEN "babashka" ELSE "python"
====
