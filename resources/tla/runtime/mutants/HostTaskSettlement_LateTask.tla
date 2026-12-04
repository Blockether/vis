---- MODULE HostTaskSettlement_LateTask ----
EXTENDS HostTaskSettlement

LateTaskMutant == /\ s.phase = "retired"
                  /\ s' = [s EXCEPT !.lateTask = TRUE]
ShellNextMutant == ShellNext \/ LateTaskMutant
ShellSpecMutant == ShellInit /\ [][ShellNextMutant]_vars
====
