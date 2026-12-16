---- MODULE RuntimeLibraryActivation_ignoreHandleCache ----
EXTENDS Naturals

\* Assumption: One JVM class loader uses the native library. JVM initialization
\* requests enter C in sequence. Both host path choices have a valid library.
VARIABLES choice, active, switches, starts, initCount, ranEarly
vars == <<choice, active, switches, starts, initCount, ranEarly>>

Init ==
    /\ choice = 1
    /\ active = 0
    /\ switches = 0
    /\ starts = 0
    /\ initCount = 0
    /\ ranEarly = FALSE

Configure ==
    /\ choice' = 3 - choice
    /\ UNCHANGED <<active, switches, starts, initCount, ranEarly>>

Resolve ==
    /\ active' = choice
    /\ switches' = IF active = 0 \/ active = choice THEN switches ELSE 1
    /\ UNCHANGED <<choice, starts, initCount, ranEarly>>

Start ==
    /\ active # 0
    /\ starts < 2
    /\ starts' = starts + 1
    /\ initCount' = IF initCount = 0 THEN initCount + 1 ELSE initCount
    /\ UNCHANGED <<choice, active, switches, ranEarly>>

Run ==
    /\ active # 0
    /\ initCount > 0
    /\ ranEarly' = (ranEarly \/ initCount = 0)
    /\ UNCHANGED <<choice, active, switches, starts, initCount>>

Next == Configure \/ Resolve \/ Start \/ Run

LibraryDoesNotSwitch == switches = 0
InitializeOnce == initCount <= 1
RunOnlyWhenStarted == ~ranEarly
====
