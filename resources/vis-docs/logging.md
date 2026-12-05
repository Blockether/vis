# Logs and diagnostics

Vis writes its log files under `~/.vis/logs/YYYY-MM-DD/` on the machine that runs the process.
They hold startup errors, command output, and diagnostics. Dates are in UTC. Process and command logs stay under their start
dates. Gateway hang reports use the capture date.

## When to use

- **Vis or the gateway has a crash or does not start.** [Find the log](#find-the-right-file) of
  that process.
- **A command or an extension printed output that you did not see.** Check the
  [log files](#find-the-right-file) and the [Python worker log](#python-runtime).
- **A task made no more progress, or the whole gateway stopped answering.** Read the
  [hang reports](#hang-reports) and the
  [evidence from outside the gateway](#when-the-whole-jvm-stops-answering).
- **A turn failed with a provider error, and you need the cause.**
  [Find a provider error](#find-a-provider-error).
- **You want to attach logs to a bug report.** [Review them first](#review-before-sharing).
- **You know a session, turn, or request ID and need every line about it.**
  [Search the logs](#search-the-logs).
- **A new session or `/reload` takes a long time.**
  [Find the slow step](#find-the-slow-step-of-a-session-start).
- **You want to know how long Vis keeps logs.** Read
  [Rotation and retention](#rotation-and-retention).

## Find the right file

For a shared gateway, look in the service account's home directory on the gateway machine. For
client logs, look in the home directory of the account that runs the client, on the client machine.
Choose the UTC date of the start or capture.
Python workers keep hang reports in their [worker directory](#python-runtime).

Paths here are relative to `~/.vis/logs/YYYY-MM-DD/`. Angle brackets mark parts that vary by run.
A process creates its log file at the first message. To change the directory, start the JVM with
`-Dvis.logs.dir=<path>`. The test suites use that option to keep logs in `target/`.

| What you need | Path | Format |
| --- | --- | --- |
| Gateway diagnostics and extension log messages | `gateway-<UTC-start>-pid<PID>.log` | Text |
| Terminal UI diagnostics | `tui-<UTC-start>-pid<PID>.log` | Text |
| Diagnostics of a short CLI run | `vis-<UTC-start>-pid<PID>.log` | Text |
| Warnings and errors of the gateway, TUI, or CLI process | `<role>-<UTC-start>-pid<PID>.problems.jsonl` | JSON lines |
| Gateway launcher output, startup failures included | `gateway-boot-<database-hash>-<time>-<random>.log` | Text |
| The stdout and stderr of a command | `shell/<session>/<id>.log` | Text |
| Python worker startup output and errors | `pyext-<worker-id>/worker.log` | Text |
| Fatal-error report of a Python JVM worker | `pyext-<worker-id>/jvm-crash-<PID>.log` | Text |
| Heap dump of a Python JVM worker, when enabled | `pyext-<worker-id>/jvm-heap.hprof` | JVM heap dump |
| Managed Clojure nREPL output | `vis-nrepl-<project>-<id>.log` | Text |
| Bash output of the standalone Python SDK | `outside/shell-<id>.log` | Text |
| Gateway hang evidence | `gateway-hang-<id>/report.json` | JSON |
| Hang evidence of a Python worker | `pyext-<worker-id>/hang.json` | JSON |
| Hang evidence of other workers | See [Runtime manuals](write-runtime.md#find-runtime-manuals) | JSON |
| JVM performance recording | `vis-<client-or-gateway>-<PID>-<UTC-start>.jfr` | Java Flight Recorder |

The process log's start time identifies the run, for example `20260914T153000Z`. Use the
`log_path` in a Bash result, even after midnight or a gateway restart. A hang warning gives
the report path.

## Search the logs

Use `zgrep` to search both the active `<name>.log` and its gzip parts. Rotated parts use
`<name>.log-<YYYY-MM-DD>d.<N>.gz`, where part `1` is the newest. A plain `grep` misses the
text inside `.gz` files. Add `*` after `.log` and search across dates.

To find gateway entries for one session, run:

```bash
zgrep -h -B 2 '<session-id>' ~/.vis/logs/*/gateway-*.log*
```

Each entry starts with the UTC time, level, and signal name. Optional `data:` and `ctx:` lines
follow. The `ctx:` line holds the session and turn IDs, so `-B 2` includes the start of the entry.

To read one compressed part, run `zless <file>.gz`.

## Find the slow step of a session start

A new session waits for Vis to load its project's extensions. Vis loads one project at a time,
so a different project's load can delay the session. To find the load records and their `data:`
lines, run:

```bash
zgrep -h -A 1 -E 'slow-request|reload-phases|load-lock-wait|package-preparation-failed|project-installing' \
  ~/.vis/logs/*/gateway-*.log*
```

| Signal | Meaning |
| --- | --- |
| `slow-request` | A gateway request took 250 ms or more. `:uri` names the request and `:ms` gives its time. |
| `reload-phases` | One extension load ended. `:phases` lists each step with its milliseconds, and `:background?` is true for a load that no session started. |
| `load-lock-wait` | A load waited 10 more seconds for another load. `:holder` names the project and the running step of that other load. `:package` and `:package-step` name the package that the other load handles: `source`, `catalog`, `git`, or `environment`. |
| `package-preparation-failed` | One declared package failed. `:error` gives the cause, such as a timeout of Extension Center. |
| `project-installing` | uv started to install the dependencies of one package. |

The `reload-phases` record breaks down the load time:

- `:lock-wait` is the time behind another load. Its `:holder` names that load.
- `:package-source` times the source check for the package named in `:detail`. `:catalog-ms` times
  the Extension Center request, and `:git-ms` times Git.
- `:package-environment` times dependency setup for the package named in `:detail`.
- `:packages` totals the time for all declared packages in one scope.

## Find a provider error

A provider error means the model call failed. Examples include a rate limit, a rejected
credential, an HTTP error, or a closed stream.

1. Open the error card in the chat to get the provider, HTTP status, and request ID.
2. Look up the failure in the process's problem log, which holds warnings and errors as JSON lines.

For `info` entries around the failure, [search the text log](#search-the-logs) by turn ID.

### Problem log

The problem log `<role>-<UTC-start>-pid<PID>.problems.jsonl` sits next to the text log. `<role>`
is `gateway`, `tui`, or `vis`. Both logs rotate, so use `zgrep`. Each line contains one JSON object:

```json
{"ts":"2026-10-12T03:28:07.499Z","level":"warn","id":"com.blockether.svar.internal.llm/retry-declined","msg":"not retrying provider failure","session_id":"36c4556d-f07e-4a40-851a-62dc18cc8caf","turn_id":"7e28b0fb-3349-405c-9d98-4cace35baed7","turn":3,"iteration":1,"query_id":"fcbaf266-5119-45a4-b7e7-8505e38886fe","request_id":"req_42","status":429,"category":"quota-exhausted","error":"Exceptional status code: 429"}
```

| Field | Meaning |
| --- | --- |
| `level` | `warn`, `error`, or `fatal`. |
| `id` | The signal name, for example `retry-declined`, `auth-provider-fallback`, or `credential-refresh-failed`. |
| `session_id`, `turn_id`, `turn` | The session and the turn that made the call. |
| `iteration`, `query_id` | The model call in the turn. Vis gives each call one query ID. |
| `request_id` | The ID that the provider gave the HTTP request. Give it to the support of the provider. |
| `status`, `category`, `error` | The HTTP status, the failure class, and the error message. |
| `data` | Other details of the signal. |

To list the problems of one session:

```bash
zgrep -h '"session_id":"<session-id>"' ~/.vis/logs/*/*.problems.jsonl*
```

The error card in the TUI and Companion shows `Log id`, the failed call's `query_id`. To find
that call's entries, run:

```bash
zgrep -h '"query_id":"<log-id>"' ~/.vis/logs/*/*.problems.jsonl*
```

Vis redacts labeled credentials such as `api_key` and `Authorization` values. It limits each text
value to 2,000 characters.

### From inside a session

The agent can use `read_session()` to get the same evidence. The `failures` and `diagnosis` fields
summarize failed steps. For a past turn, search the problem log by `turn_id` or `query_id`.

## Python runtime

A session uses one sandbox worker process and a second process for all its trusted Python
extensions. Each worker writes to `pyext-<worker-id>/worker.log`. When the worker stops, Vis
removes its directory if all its files are empty.

Python `print()` output goes to the execution result. Extension logs written with
`logging.getLogger(__name__)` go to the gateway log. A source build without a packaged Python
worker runs the worker on the JVM. That worker puts fatal-error reports and optional heap dumps
next to `worker.log`.

## Hang reports

The gateway watchdog captures a report before it cancels a stalled turn, including one waiting
for a model. It also captures a report before it gives up on a cancellation. The watchdog waits
at most 500 ms for the capture and skips new captures while one is in progress.

`report.json` lists the session and turn IDs and the phase or cancellation reason. The gateway
captures up to 256 thread stacks inside its own process, with the stalled turn's thread first.
Each stack keeps the first 64 and last 48 frames if it needs trimming. On the JVM, the report
includes platform and virtual threads. Without a JVM thread dump, it includes platform threads
and the virtual workers that Vis started.

### When a sandbox worker stops answering

Vis writes `hang.json` before it stops a Python worker after a block timeout or a failed control
request. For Python, an unacknowledged Stop also triggers a report. A block error does not
trigger a report. Vis stops the worker to discard the failed block's changes.
For other workers, find report conditions in [Runtime manuals](write-runtime.md#find-runtime-manuals).

The report lists the worker PID, the reason, the active and last completed RPC calls, and up to
128 JVM thread stacks. See [Diagnosing an unresponsive worker](python-sandbox.md#diagnosing-an-unresponsive-worker)
for the location and contents of `python-stacks.log` and what to redact.

### When the whole JVM stops answering

A local Vis CLI client can diagnose an unresponsive JVM gateway from outside the process. The
client must first pass an authenticated health check and keep checking the connection. When a
later check fails, the client runs `jcmd` to capture platform and virtual threads. The same JVM
must still be running, with `jcmd` next to its Java executable. Native and remote gateways do not
support this capture.

The client writes `threads.json`, `attach.log`, and `report.json` to `gateway-hang-<id>/` under its
own dated log directory, not the gateway's. Each client tries at most once per minute. The helper
has five seconds, and `report.json` records failed or timed-out attempts.

The helper does not signal, stop, or restart the gateway. Once the JVM accepts a dump, stopping
the helper does not cancel the dump.

## Rotation and retention

Vis applies these retention rules:

- **Age.** Vis removes files that last changed more than 14 days ago, then removes empty directories.
  The rule covers the full log tree, including rotated logs, shell and Python worker output, hang
  reports, JFR recordings, and heap dumps. It uses the file's age, not its folder's date.
- **Cleanup times.** Engines skip cleanup for the first 30 seconds, then clean up about once an hour
  while running. Engines with the same Vis home and log directory share the last cleanup time.
- **Process logs and problem logs.** Logs rotate daily or at 8,000,000 bytes. Vis keeps eight gzip
  parts per day for 14 days.
- **Hang reports.** After a capture completes, Vis keeps the ten newest completed reports across
  dates. The 14-day cleanup removes incomplete captures.
- **JFR recordings.** Enable recording with `VIS_JFR=1` or `--jfr`. Vis keeps the six newest existing
  recordings across dates when it starts a recording, so the new one can be a seventh file.
  Vis dumps the recording on exit, up to 128 MiB for a client and 256 MiB for a gateway.
- **Bash logs.** Deleting a session removes its Bash logs across all dates.

The standalone Python SDK also removes Bash logs after 14 days. Cleanup runs after the first Bash
command starts and hourly while that Python process runs. The logs share `~/.vis/logs/` by default.
`VIS_OUTSIDE_HOME` moves them to `<VIS_OUTSIDE_HOME>/logs/YYYY-MM-DD/outside/` without changing retention.

If a short CLI or Python process exits before cleanup finishes, expired files stay until a later
run. Each engine logs its cleanup passes. Search for `janitor` to find them. To keep a file longer,
copy it out of the log tree.

## Review before sharing

Share only the lines that show the problem.

| File | What it can hold |
| --- | --- |
| Command output and ordinary logs | Anything that the command or the extension prints: credentials, private code, and local paths |
| JVM fatal-error reports | Environment and memory details |
| Heap dumps | Process memory. Do not share one without a separate privacy review |
| Hang reports | Paths and application details in thread names and stacks. The metadata has no prompts, tool arguments, HTTP bodies, or credentials |

On POSIX filesystems, gateway hang-report directories have mode `700` and their files have mode `600`.
The Python worker `hang.json` files also have mode `600` on POSIX. Other filesystems
use the access controls that the account inherits. These permissions apply to hang reports only,
not to each file in the log tree.

## Session state is separate

`~/.vis/gateway/events/<session-id>.ndjson` holds one session's conversation and tool data.
Log cleanup leaves the journal alone. A separate cleanup removes journals that last changed more
than 14 days ago. Configuration, credentials, and session databases also live outside the log tree.

If a bug report needs conversation context, share a reviewed [session export](sessions.md#export-a-session).
Do not share raw event journals, databases, or credential files.

## See also

- To prepare a reproduction and share only relevant excerpts, read [Reporting a bug](reporting-bugs.md).
- To set up, check, or stop the gateway, read [Running a gateway](gateway-service.md).
- To log a message or show a notice from an extension, read [Logging and notifications](extension-api.md#logging-and-notifications).
