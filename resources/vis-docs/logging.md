# Logs and diagnostics

Vis writes its log files under `~/.vis/logs/YYYY-MM-DD/` on the machine that runs the process.
They hold startup errors, command output, and worker diagnostics. Dates are in UTC. Each file stays
under the date when its process or command started.

## When to use

- **The gateway does not start.** Read the [gateway boot log](#find-the-right-file).
- **A command printed output that you did not see.** Read the
  [command log](#find-the-right-file) of that Bash call.
- **A sandbox worker stopped answering.** Read the [hang reports](#hang-reports).
- **A turn failed with a provider error, and you need the cause.**
  [Find a provider error](#find-a-provider-error).
- **You want to attach logs to a bug report.** [Review them first](#review-before-sharing).
- **You want to know how long Vis keeps logs.** Read
  [Rotation and retention](#rotation-and-retention).

## Find the right file

For a shared gateway, look in the service account's home directory on the gateway machine. For
client logs, look in the home directory of the account that runs the client, on the client machine.
Choose the UTC date of the start. `VIS_HOME` moves the whole tree from `~/.vis`.

Paths here are relative to `~/.vis/logs/YYYY-MM-DD/`. Angle brackets mark parts that vary by run.

| What you need | Path | Format |
| --- | --- | --- |
| Output of a managed gateway start, startup failures included | `gateway-boot-<database-hash>-<time>-<PID>.log` | Text |
| The stdout and stderr of a Bash command | `shell/<session>/<id>.log` | Text |
| Model call retries and fallbacks of a session, with the provider error | `routing/<session>.jsonl` | JSON Lines |
| Startup output and errors of a session worker | `runtime-<id>/worker.log` | Text |
| Standard output of a session worker | `runtime-<id>/worker-stdout.log` | Text |
| Hang evidence of a session worker | `runtime-<id>/hang.json` | JSON |
| Stack sample of a session worker, when the worker sends one | `runtime-<id>/runtime-stacks.txt` | Text |

The terminal client writes its own log to `~/.vis/logs/tui/tui-<time>-pid<PID>.log` on the client
machine. Use the `log_path` in a Bash result to find its command log, even after midnight or a gateway
restart. A hang warning gives the report path. A foreground gateway writes its own diagnostics to
standard error. Redirect standard error to keep them.

## Find a provider error

A provider error means the model call failed. Examples include a rate limit, a rejected
credential, an HTTP error, or a closed stream.

1. Open the error card in the chat to get the provider, HTTP status, and request ID.
2. Give the request ID to the support of the provider.

The agent can use `read_session()` to get the same evidence. The `failures` and `diagnosis` fields
summarize failed steps. `read_session(view="logs")` lists the Bash command logs and routing logs of
the session and reads them in pages. See [Inspect the record of a session](sessions-api.md#inspect-the-record-of-a-session).

## Hang reports

Each session worker has its own `runtime-<id>/` directory. Vis creates it when the worker starts.

### When a sandbox worker stops answering

Vis writes `hang.json` before it stops a worker after a block timeout or a failed control request.
A block error does not trigger a report. Vis stops the worker to discard the failed block's changes.
For the conditions of each runtime, read [Runtime manuals](write-runtime.md#find-runtime-manuals).

The report lists the worker PID, the reason, and the active and last completed calls. If the worker
offers stack samples, Vis also writes `runtime-stacks.txt`. See
[Diagnosing an unresponsive worker](python-sandbox.md#diagnosing-an-unresponsive-worker) for what
to redact.

## Rotation and retention

Vis writes logs only to files under `~/.vis/logs/`, never to the session database. Each process,
Bash command, and session routing log has its own file. A new dated folder starts each UTC day.

The gateway runs log maintenance when its database opens and every 6 hours after that:

1. It deletes each log file that did not change for longer than the age limit.
2. It deletes the oldest log files until the log tree is under the size limit.
3. It removes the folders that are then empty.

A file that changed in the last 10 minutes stays, because a process can still write to it. Set
these variables before the gateway starts. A value of `0` turns the limit off.

| Variable | Default | Purpose |
| --- | ---: | --- |
| `VIS_LOG_RETENTION_DAYS` | `14` | Age limit in days |
| `VIS_LOG_MAX_MB` | `1024` | Size limit of the whole log tree in MB |

`vis-agent doctor` lists the log files that maintenance will delete. `vis-agent doctor --purge`
deletes them at once, and `--days N` sets the age limit for that run. Deleting a session deletes
its Bash command logs and routing logs at once. To keep a file, copy it out of the log tree.

## Review before sharing

Share only the lines that show the problem.

| File | What it can hold |
| --- | --- |
| Command output and worker logs | Anything that the command or the extension prints: credentials, private code, and local paths |
| Hang reports and stack samples | Paths and application details in call names and stacks |

On POSIX filesystems, `hang.json` has mode `600`. Other filesystems use the access controls that the
account inherits.

## Session state is separate

`~/.vis/gateway/events/<session-id>.ndjson` holds one session's conversation and tool data.
Configuration, credentials, and session databases also live outside the log tree.
The session database keeps no logs. An older database kept the routing trace in a table. When this
Vis opens such a database, it writes those rows to `routing/` files and then removes the table.

If a bug report needs conversation context, share a reviewed [session export](sessions.md#export-a-session).
Do not share raw event journals, databases, or credential files.

## See also

- To prepare a reproduction and share only relevant excerpts, read [Reporting a bug](reporting-bugs.md).
- To set up, check, or stop the gateway, read [Running a gateway](gateway-service.md).
- To log a message or show a notice from an extension, read [Logging and notifications](extension-api.md#logging-and-notifications).
