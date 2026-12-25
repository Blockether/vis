# Logs and diagnostics

Vis logs startup errors and worker diagnostics under
`~/.vis/logs/YYYY-MM-DD/` on the machine that runs the process. Use the UTC start date.

## Find the right file

Check the home of the service or client account. `VIS_HOME` replaces `~/.vis`.
Paths below start in the dated folder. Parts in angle brackets vary by run.

| What you need | Path | Format |
| --- | --- | --- |
| Output of a managed gateway start, startup failures included | `gateway-boot-<database-hash>-<time>-<PID>.log` | Text |
| Model call retries and fallbacks of a session, with the provider error | `routing/<session>.jsonl` | JSON Lines |
| First 64 KiB of an extension worker’s standard error | `runtime-<id>/worker.log` | Text |

| Other logs | Where to look |
| --- | --- |
| Bash stdout and stderr | `~/.vis/tool-output/YYYY-MM-DD/shell/<session>/<id>.log` |
| Bash task still in the session | `stdout` and `stderr` of the task from `await bash.get(id)` |
| Foreground gateway | Redirect standard error to save it |

## Find a provider error

For rate limits, rejected credentials, HTTP errors, or closed streams, open the chat's
error card for the provider, HTTP status, and request ID. Give the ID to provider support.

The agent gets the same details with `read_session()`. An iteration lists its routing
failures, a block its Bash processes; `await block.shells[0].output.read()` reads one log whole.
[Read the session history](sessions-api.md#read-the-history-of-a-session).

## Rotation and retention

Gateway diagnostic logs and session routing logs live under `~/.vis/logs/`.
The gateway cleans up when the database opens and every 6 hours. It deletes files past
the age limit, then the oldest files until the tree fits the size limit, then empty folders.
Files changed in the last 10 minutes stay.

Set limits before gateway startup. `0` disables a limit.

| Variable | Default | Purpose |
| --- | ---: | --- |
| `VIS_LOG_RETENTION_DAYS` | `14` | Age limit in days |
| `VIS_LOG_MAX_MB` | `1024` | Size limit of the whole log tree in MB |

| Action | Result |
| --- | --- |
| `vis-agent doctor` | List logs due for deletion |
| `vis-agent doctor --purge` | Delete them now |
| `--days N` | Set the age limit for this run |
| Delete a session | Delete its Bash and routing logs now |
| Copy a log out of the tree | Keep it |

## Full tool output

The live turn and saved transcript show the same shortened `stdout`.
Ask the agent to read the execution log for more. The gateway stores the full result under
`~/.vis/tool-output/` if it is at most 64 MiB. Inline `stdout` is at most 64 KiB, including
its omission marker.

Bash writes to the same execution log tree. `sh.stdout` and `sh.stderr` read the whole text from
that log. `read_session()` shows retained
Bash logs on the block that started them, and `block.stdout` reads the whole runtime output.

Full output expires after 3 days. The transcript and its shortened result stay. The gateway
cleans up at startup and every 6 hours. The log of a process that still runs stays. Set
`VIS_OUTPUT_RETENTION_DAYS` before startup to change the age limit, or set it to `0` to disable
expiry. This does not rewrite output already stored inline by older versions.

A command that prints nothing leaves no log. `read_session()` still shows it with its exit code.

## Review before sharing

Share only relevant lines. [Report a bug](reporting-bugs.md).

| File | What it can hold |
| --- | --- |
| Command output and worker logs | Anything that the command or the extension prints: credentials, private code, and local paths |


## Session state is separate

Session databases, configuration, and credentials live outside the log tree. Live events stay in
memory. An older Vis kept them in `~/.vis/gateway/events/`; nothing reads these files now, and
`vis-agent doctor --purge` deletes them by the age limit. `--days 0` deletes all of them. On open, Vis moves any
routing trace table to `routing/` files and drops the table.

Share a reviewed [session export](sessions.md#export-a-session) for context. Keep raw
databases and credentials private.
