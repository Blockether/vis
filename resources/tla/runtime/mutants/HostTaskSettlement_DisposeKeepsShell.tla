---- MODULE HostTaskSettlement_DisposeKeepsShell ----
EXTENDS HostTaskSettlement

DisposeShellsMutant == /\ s.phase # "disposed"
                 /\ LET stopped == {}
                    IN s' = [s EXCEPT !.phase = "disposed", !.live = @ \ stopped,
                                     !.stopped = @ \cup stopped, !.waits = {}]

ShellNextMutant == \/ LateTask \/ OpenBlock \/ RetireShells \/ ReplaceShellWorker \/ DisposeShellsMutant
             \/ Idle \/ \E shell \in LocalShells : StartShell(shell) \/ AwaitShell(shell)
                                          \/ StopShell(shell) \/ AttachShell(shell)
ShellSpecMutant == ShellInit /\ [][ShellNextMutant]_vars
====
