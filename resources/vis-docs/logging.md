# Logs and diagnostics

Vis logs startup errors, command output, and worker diagnostics under
`~/.vis/logs/YYYY-MM-DD/` on the machine that runs the process. Use the UTC start date.

## Find the right file

Check the home of the service or client account. `VIS_HOME` replaces `~/.vis`.
Paths below start in the dated folder. Parts in angle brackets vary by run.

| What you need | Path | Format |
| --- | --- | --- |
| Output of a managed gateway start, startup failures included | `gateway-boot-<database-hash>-<time>-<PID>.log` | Text |
| The stdout and stderr of a Bash command | `shell/<session>/<id>.log` | Text |
| Model call retries and fallbacks of a session, with the provider error | `routing/<session>.jsonl` | JSON Lines |
| Startup output and errors of a session worker | `runtime-<id>/worker.log` | Text |
| Standard output of a session worker | `runtime-<id>/worker-stdout.log` | Text |
| Hang evidence of a session worker | `runtime-<id>/hang.json` | JSON |
| Stack sample of a session worker, when the worker sends one | `runtime-<id>/runtime-stacks.txt` | Text |

| Other logs | Where to look |
| --- | --- |
| Terminal client | `~/.vis/logs/tui/tui-<time>-pid<PID>.log` on the client |
| Bash after midnight or a restart | `log_path` in the Bash result |
| Worker hang | Path in the hang warning |
| Foreground gateway | Redirect standard error to save it |

## Find a provider error

For rate limits, rejected credentials, HTTP errors, or closed streams, open the chat's
error card for the provider, HTTP status, and request ID. Give the ID to provider support.

The agent gets the same details with `read_session()`. `failures` and `diagnosis` summarize
failed steps. `read_session(view="logs")` lists and pages through Bash and routing logs.
[Inspect a session](sessions-api.md#inspect-the-record-of-a-session).

## Hang reports

Vis creates `runtime-<id>/` at worker startup.

### When a sandbox worker stops answering

After a block timeout or failed control request, Vis writes `hang.json` before stopping
the worker to discard the failed block's changes. A block error alone produces no report.
[Runtime manuals](write-runtime.md#find-runtime-manuals).

The report gives the worker PID, reason, and active and last completed calls. Vis saves
`runtime-stacks.txt` if the worker sends stack samples.
[What to redact](python-sandbox.md#diagnosing-an-unresponsive-worker).

## Rotation and retention

Each process, Bash command, and session routing log gets its own file under `~/.vis/logs/`.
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

## Review before sharing

Share only relevant lines. [Report a bug](reporting-bugs.md).

| File | What it can hold |
| --- | --- |
| Command output and worker logs | Anything that the command or the extension prints: credentials, private code, and local paths |
| Hang reports and stack samples | Paths and application details in call names and stacks |

`hang.json` uses mode `600` on POSIX. Other filesystems use the account's inherited permissions.

## Session state is separate

`~/.vis/gateway/events/<session-id>.ndjson` holds conversation and tool data. Configuration,
credentials, and session databases also live outside the log tree. On open, Vis moves any
routing trace table to `routing/` files and drops the table.

Share a reviewed [session export](sessions.md#export-a-session) for context. Keep raw
journals, databases, and credentials private.
