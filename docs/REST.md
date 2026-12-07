# Routes and command line

The route table in [COMPAT.md](COMPAT.md) shows whether a route has a handler.
It does not show full compatibility. The Golden table shows the measured result.

## Host connections

- `SessionHost::runtimes` and `SessionHost::run_block` need the active guest
  runtime. The default does not list runtimes or run code. A workspace root
  change calls `release_session` to discard the old worker. The browser does
  not supply these native services.
- `FileHost::files` accepts `Content`, `Preview`, `Open` and `Suggest`. When
  the host implements these calls, use the session's read grant. Do not use a
  gateway-wide grant. A media link authorizes one GET request target; it does
  not grant access to the file outside the session policy.
- `events::Sources` supplies legacy topic streams and can replace the SDK
  event source. The built-in SDK subscriptions work within one named lease.
  They do not publish to extension callbacks or the internal event bus.
- `SiteHost` supplies installed documentation, brand data and proxy status.
  The native host does not start a proxy listener. `/metrics` has real lease
  and event counts. Some host counters and the auth breaker use initial values.
- `Snapshots` supplies export, import and trajectory operations. The native
  implementation uses the same generation-27 database as the session host.
  The browser does not implement this port.

## Known differences

- Upload staging has byte, count and time limits. It does not transcode media
  or expose every attachment type during a queued or running turn.
  Page notes are stored but do not enter the model prompt. File suggestions
  do not use ignore rules, Git status or a recent-use score.
- VISSNAP v3 export and import move one session with its stored rows. They do
  not move its Council, child sessions, Activity, managed tree or external
  attachment bytes. The importer does not apply the exported settings or map
  every embedded attachment ID. ATIF is export only; its step and tool detail
  is not complete. Transcript inspect does not implement every selector.
  Export redaction does not cover every credential form or source.
- `vis-micro` serves exported manual HTML from `VIS_DOCS_DIR` or `vis-docs`
  next to the executable. A missing file returns a path-specific 404. The
  web command needs a separate Companion bundle, installed in `VIS_WEB_DIR`
  or `vis-web` next to the executable. It does not download the bundle. Pairing
  prints a link, not a QR code. The CLI does not attach to HTTPS directly.
- The CLI prints plain text deltas as they arrive. Advanced print modes and
  some output formats differ; the command does not reconnect to a lost stream.
  Provider operations go through the gateway port. A live provider was not tested.

Run `tests/sdk_smoke.py` with the released `vis-agent==0.9.2` SDK and a build
with `golden-test`. Run `tests/cli_rest_smoke.py` with the same build. Both
scripts accept a binary path and use a temporary home and free loopback ports.
Only the CLI smoke sends model requests, to its local scripted provider.
