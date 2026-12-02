Start `python3 shell_probe.py hold` with `sh = await bash(...)`. Do not set `wait` on this call. Use `done, pending = wait(sh, timeout=1)` and get `running` from `sh in pending`. Read `sh.snapshot().out` while the process runs. If `hold-started` is not visible yet, read the snapshot again after a short `asyncio.sleep`.

Call `sh.cancel()`, then use `wait(sh, timeout=10)` and check `sh.cancelled()`. Start `python3 shell_probe.py finish` with `await bash(..., wait=10)`. Read the exit code and output from its handle. Do not stop either command with an external command. Do not change files.

Print one JSON object with keys `running`, `start_output`, `cancelled`, `exit`, and `output`. Answer `bash-task-ok` only if you saw `hold-started` while the first process was running, its cancellation succeeded, and the second process exited with code 0 and printed `finish-ok`.
