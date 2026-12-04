---- MODULE HostTaskSettlement_SweepPriorShell ----
EXTENDS HostTaskSettlement

RetireShellsMutant == /\ s.phase = "failed"
                /\ LET kept == {}
                       stopped == (s.live \cap LocalShells) \ kept
                   IN s' = [s EXCEPT !.phase = "retired", !.live = @ \ stopped,
                                    !.stopped = @ \cup stopped, !.waits = {},
                                    !.keptPrior = s.live \cap s.before \subseteq kept,
                                    !.stoppedFailed = (s.live \cap LocalShells) \ s.before \subseteq stopped]

ShellNextMutant == \/ LateTask \/ OpenBlock \/ RetireShellsMutant \/ ReplaceShellWorker \/ DisposeShells
             \/ Idle \/ \E shell \in LocalShells : StartShell(shell) \/ AwaitShell(shell)
                                          \/ StopShell(shell) \/ AttachShell(shell)
ShellSpecMutant == ShellInit /\ [][ShellNextMutant]_vars
====
