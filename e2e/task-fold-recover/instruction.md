Start `python3 fold_probe.py` with `sh = await bash(..., stdin="tty")`. Print its task name and the output that shows `ready`. Save only the task name for your next block. Do not send input yet.

In your next Python block, first fold the completed prefix with the fold key from the previous tool result. Include the task name in the gist. Use `asyncio.all_tasks()` after the fold to find the running handle by task name. Do not use the original handle variable.

Print the name of the recovered handle before sending input. Send the line `release` with its `type` method. Use `wait(recovered, timeout=10)`, then print the exit code and output as a JSON object with keys `exit` and `out`. Answer `fold-task-ok` and the final line from the command. Do not start a second process or change files.
