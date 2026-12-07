# Browser replay results

## Current replay

The counts are matching exchanges out of all exchanges. No exchange was
unimplemented. The scripted provider uses loopback only. The base column
is the measured Chrome replay on gateway `38e3df7f`.

| Edition and set | Base Chrome | Chrome 157.0.8103.80 | Firefox 157.0 | WebKit 27.2 |
| --- | ---: | ---: | ---: | ---: |
| Micro suite, `bin/web-test` | — | 504 / 504 | 504 / 504 | 504 / 504 |
| Full suite, `bin/web-test-inference` | — | 14 / 14 | 14 / 14 | 14 / 14 |
| Micro `attachment-refusals` | — | 12 / 12 | 12 / 12 | 12 / 12 |
| Micro `read-fresh-providers` | — | 8 / 8 | 8 / 8 | 8 / 8 |
| Micro `read-populated-openapi` | — | 14 / 14 | 14 / 14 | 14 / 14 |
| Micro `read-populated-sdk` | — | 30 / 30 | 30 / 30 | 30 / 30 |
| Micro `read-populated-turns` | — | 29 / 32 | 29 / 32 | 29 / 32 |
| Micro `loose-access-settings` | — | 0 / 1 | 0 / 1 | 0 / 1 |
| Full `clients` | 4 / 6 | 4 / 6 | 4 / 6 | 4 / 6 |
| Full `health` | 6 / 7 | 6 / 7 | 6 / 7 | 6 / 7 |
| Full `read-fresh-gateway` | 8 / 11 | 9 / 11 | 9 / 11 | 9 / 11 |
| Full `read-populated-gateway` | 21 / 24 | 22 / 24 | 22 / 24 | 22 / 24 |
| Full `read-populated-media` | 33 / 35 | 34 / 35 | 34 / 35 | 34 / 35 |

The micro suite ran 48 replay sets. The full suite ran four replay sets
and also checked local inference, live voice, and model import on each
engine. These totals exclude the open sets below the suite rows.

`web/REQUIRED` now includes the four matching micro sets. The turn set
still differs on context, prompt and usage. The loose-access set needs a
native local extension settings group. The open full sets remain outside
the HTTP gate.

The shared metrics route reports the configured default of 50 when the
host does not supply a limit. The browser does not enforce a native global
turn limit. The populated replay retains 21 events, not 18. The three
missing events were `chunk.response-parse` at sequence numbers 7, 14 and
24. A Worker restart preserves them for full replay. Settled replay still
omits them. The browser cannot deliver Web Push, so push is unavailable.

For the media replay, stage the pinned speech packs and sample pack. Use
the recording to select the Laya INT8 install state. This changes the
package manifest, not the replies that the comparator reads. On the Vis
0.10.0 recording, Laya INT8 is not installed. The one remaining difference
is live ASR: the owner page uses Parakeet, not native VibeVoice ASR.

After the full inference tests, keep `VIS_WEB_MODEL_ARCHIVES` set to the
directory of pinned downloads. Run `web/full/stage.py` with
`--out target/web-full` and
`--recorded-media tests/golden/read-populated-media.json`. The full
inference tests use the pinned Laya INT8 pack to test actual inference.
Then replay the media set:

```sh
node web/browser-golden.mjs --full --durable --stage-provider read-populated-media
```

### Boot size on gateway base `38e3df7f`

The first full row uses the same package without model packs in both runs.
The full suite also stages model packs, including Laya INT8. This adds
entries to the boot catalog, but the weights and the inference Worker are
not boot files. The media replay row uses the recorded install state
without Laya INT8 in both runs.

| Browser boot (bytes) | Base raw | Changed raw | Base gzip | Changed gzip | Gzip cap | Base Brotli | Changed Brotli |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Micro | 1,076,710 | 1,076,727 | 399,573 | 399,611 | 400,165 | 326,608 | 326,464 |
| Full | 1,126,433 | 1,126,449 | 416,855 | 416,842 | 418,043 | 339,825 | 340,036 |
| Full with model packs | 1,126,715 | 1,126,731 | 416,907 | 416,894 | 418,043 | 339,873 | 340,084 |
| Full with media replay packs | 1,126,691 | 1,126,707 | 416,892 | 416,879 | 418,043 | 339,859 | 340,070 |

Only the shared metrics fix changes the boot code. The event write is in
the lazy turns Wasm. There are no new dependencies or size limit changes.

## Replay on gateway base `175ced02`

The local replay uses Chrome 157.0.8103.80 and gateway base `175ced02`.
The script does not use a live provider. All compared exchanges are implemented.

| Edition and set | Base | With these changes | Remaining difference |
| --- | ---: | ---: | --- |
| Micro `read-populated-turns` | 29 / 32 | 29 / 32 | `/context` cannot report native state. `/prompt` reports 289 characters of browser context for the remote runtime instead of 5,276 characters of native context and instructions. `/usage` starts with `System instructions`, not `Agent name`. |
| Full `clients` | 4 / 6 | 4 / 6 | Both capabilities reads report push unavailable. |
| Full `health` | 6 / 7 | 6 / 7 | The capabilities read reports push unavailable. |
| Full `read-fresh-gateway` | 8 / 11 | 8 / 11 | Metrics report concurrency 0, not 50. Capabilities and devices report push unavailable. |
| Full `read-populated-gateway` | 21 / 24 | 21 / 24 | Metrics report 18 retained events, not 21. Capabilities and devices report push unavailable. |
| Full `read-populated-media` | 32 / 35 | 33 / 35 | The staged Laya INT8 model reports installed. Live voice uses page Parakeet, not native VibeVoice ASR. |

The base package did not have prompt vocabulary and returned a typed 503
`tokenizer-unavailable`. With the pinned vocabulary, `/prompt` returns its
actual browser data. The separate installed-package test checks that prompt
inspection shows the same runtime rules and capabilities as the provider
receives, in the same order. A remote runtime that does not supply these
texts cannot report them. A separate `cover-session-run` replay passed 3 of 3
in five base runs and in the changed package; it uses an isolated native
backend for the second POST.

The base media run did not have the Piper sample pack. A repeat with the
samples but without four voice model archives still matched 32 of 35:
the other Piper voices were unavailable instead of absent. With the verified
pinned sample pack and all five Piper voices staged, it matched 33 of 35.
The extra match is from staging the media packs, not a wire change.

The reported counts and typed unavailable states are not normalized to the
native recording.

| Asset (bytes) | Base | With these changes |
| --- | ---: | ---: |
| Browser micro boot, gzip | 399,568 | 399,568 |
| Browser full boot, gzip | 416,916 | 416,939 |
| Browser micro lazy turns Wasm, gzip | 1,393,303 | 1,394,151 |
| Browser full lazy turns Wasm, gzip | 1,422,903 | 1,423,950 |
| macOS arm64 `vis-micro`, stable Rust | 7,949,712 | 7,949,712 |
| macOS arm64 `vis`, stable Rust | 9,247,856 | 9,247,856 |

The full boot Wasm is unchanged. The full catalog lists the additional
Piper assets and adds 23 gzip bytes. Only the lazy turns Wasm contains the
prompt change. No dependency or native binary changed.

## Browser micro: populated replay

These loopback runs use recordings from Vis
`21fe5a13815220dd64e01328aa3ade859766b126` on gateway base `cd9396f2`.
The replay compares status, headers, body, and recorded event order. It does
not ignore differences in prompt or context data. No exchange in the table
is unimplemented.

| Set | Chromium 157 | Firefox 159 | WebKit 27.2 |
| --- | ---: | ---: | ---: |
| `read-populated-sessions` | 34 / 34 | 34 / 34 | 34 / 34 |
| `cover-provider-management` | 6 / 6 | 6 / 6 | 6 / 6 |
| `read-populated-providers` | 21 / 21 | 21 / 21 | 21 / 21 |
| `read-populated-turns` | 29 / 32 | 29 / 32 | 29 / 32 |

`web/REQUIRED` includes the first three sets. The fourth remains outside the
gate. Its three replies differ from the native recording:

- `/context` returns saved browser state. It has no native session access,
  environment, or Council context to report.
- `/prompt` uses the browser prompt that the model receives. It does not
  include native runtime guidance or the native checkout instructions. The
  browser uses the same tokenizer and prompt inspection code as native.
- `/usage` uses browser prompt parts. The first part in the health breakdown
  is `System instructions`, not the native `Agent name` part in those runs.

Shared prompt assembly makes both native and web usage start with
`Agent name`. The Chromium micro replay still matches 29 of 32 populated
turn exchanges.

The session replay checks `/cd` without a path. A path change requires a
workspace and returns a typed error. `/test` and `/net-probe` also return
typed errors without their native services. `/reload` uses an approved
extension relay when one is present. `/slashes` and `/usage` use saved state
and do not start a model call.

The Companion passed in all three browsers.
The fixture pairs with the OPFS gateway, lists and creates sessions, sends a
turn, submits a View, and reads an attachment. Separate turn fixtures check
one module Worker per lease, output limits, cancel, timeout, and saved tool
attachments. The provider fixtures use a loopback metadata relay. They do not
test a live vendor, login, or a production relay.

See [BROWSER.md](BROWSER.md) for the Worker, tokenizer, and metadata ports.

### Size on gateway base `cd9396f2`

| Asset (bytes) | Base | With these changes |
| --- | ---: | ---: |
| Browser micro boot, gzip | 454,130 | 398,970 |
| Browser micro boot, raw | 1,229,735 | 1,075,283 |
| Browser micro boot, Brotli | 368,413 | 326,055 |
| Browser lazy routes WASM, gzip | 470,236 | 529,630 |
| Browser lazy turns WASM, gzip | 1,281,079 | 1,337,201 |
| Browser local runtime launcher, gzip | — | 743 |
| macOS arm64 `vis-micro`, stable Rust | 8,059,968 | 8,076,624 |
| macOS arm64 `vis`, stable Rust | 9,373,760 | 9,390,416 |

The boot limit is 474,175 gzip bytes. Routes for agents, Council publish,
SDK state, trajectory snapshots, and provider metadata now load on demand.
Native binaries add 16,656 bytes each, mainly for shared context, trajectory,
and slash command behavior. No Cargo dependency changed. Prompt inspection
loads the vocabulary and character table only when needed. Their raw sizes are
3,613,922 and 25,384 bytes. They are not boot or turn assets.

## Historical replay

These runs used Chromium 157 and the static browser package. The first run used
gateway main `0cf5080d`. The second used the browser changes on gateway main
`695166f2`. A later replay on `120755ff` uses the same recordings as the
second. The table compares the first and current runs; a recording change
between them affects counts. The provider and runtime are loopback fixtures.

From the repository root, build the package and replay the sets:

```sh
VIS_BUILD_JOBS=2 bin/web-package
VIS_BUILD_JOBS=2 bin/build -p vis-golden --example browser_replay
node web/browser-golden.mjs
node web/browser-golden.mjs --durable --stage-provider settings m1 \
    read-fresh-sessions read-populated-sessions read-fresh-events \
    read-populated-events automation-routes council-idle subagents-idle \
    view-input-receipt view-live-owner read-populated-turns read-fresh-turns \
    read-fresh-sdk errors read-fresh-openapi provider-auth-refusals
```

The counts are **match / diff**. No exchange was unimplemented by the replay
runner. A typed error can still differ from the recording. The runner reports
the first difference in each exchange and exits with status 1 if any differ.

| Set | `0cf5080d` | `120755ff` |
| --- | ---: | ---: |
| `health` | 6 / 1 | 6 / 1 |
| `auth` | 9 / 0 | 9 / 0 |
| `clients` | 4 / 2 | 4 / 2 |
| `settings` | 8 / 7 | 15 / 0 |
| `m1` | 19 / 1 | 20 / 0 |
| `read-fresh-sessions` | 16 / 5 | 19 / 2 |
| `read-populated-sessions` | 21 / 13 | 25 / 9 |
| `read-fresh-events` | 5 / 0 | 5 / 0 |
| `read-populated-events` | 10 / 8 | 12 / 6 |
| `automation-routes` | 11 / 0 | 11 / 0 |
| `council-idle` | 15 / 0 | 15 / 0 |
| `subagents-idle` | 10 / 0 | 10 / 0 |
| `view-input-receipt` | 12 / 0 | 12 / 0 |
| `view-live-owner` | 14 / 0 | 14 / 0 |
| `read-populated-turns` | 10 / 22 | 18 / 14 |
| `read-fresh-turns` | 7 / 12 | 19 / 0 |
| `read-fresh-sdk` | 15 / 2 | 17 / 0 |
| `errors` | 4 / 0 | 4 / 0 |
| `read-fresh-openapi` | 1 / 0 | 1 / 0 |
| `provider-auth-refusals` | 0 / 5 | 5 / 0 |

`bin/web-test` checks `auth` and all 13 sets listed in `web/REQUIRED`.
On `120755ff` they match all 157 exchanges. The full browser table has 241
matches and 34 differences in this run. The earlier `695166f2` receipt had
240 matches and 35 differences, including 24 / 10 in populated sessions.
A focused repeat on `120755ff` also got 24 / 10: the first fleet SSE snapshot
had no `current_turn_id`. Replay can start after a fast fixture turn ends.

On `120755ff`, `node web/browser-turns.mjs` and `node web/browser-durable.mjs`
each passed 10 of 10 fresh Chromium runs. The full replay still exits 1 on
the differences above.

The provider fixture configures the recorded model rates. The browser does not
use native catalog prices when a profile has no rates.

### Differences in the historical replay

The table above records these differences on `120755ff`. See the current
populated replay at the top of this page for the later fixes.

- `health` and `clients`: The browser does not claim native push delivery.
- Session reads: The browser has no local runtime package, local workspace
  commands, file suggestions, or snapshot export. The populated reads also
  differ in client counts and presentation IDs.
- Populated events: Browser replies and replay do not yet match the recorded
  presentation ID order, runtime display language, and client counts. Fleet
  replay can start after a fast fixture turn ends, so its status snapshot can
  differ from the recording that was taken during that turn.
- Turn reads: Browser Activity, context, prompt, trajectory, and Markdown
  export still differ. The staged profile now reports the recorded
  costs, but the usage health breakdown and runtime display language in
  traces still differ.
- Provider reads for a configured browser profile cover one provider and one
  model. The replay of the unconfigured registry and authentication refusals
  does not test discovery, quotas, or vendor login.

## Companion client

The loopback fixture runs the Companion web client with no source changes. The
fixture starts a browser gateway with OPFS and a test pairing token. In
Companion, open Settings, select Add a machine, and paste the pairing link.
Open the session from the list, send a text message, and wait for the reply.
The provider fixture runs on a second origin. This check does not use a Vis
account, the native gateway, or a live provider.

Before the fix, Companion connected and got a text reply, but these requests
returned HTTP 503 after pairing: `GET /v1/provider-presets`,
`GET /v1/machines/order`, `PUT /v1/sessions/:id/read`, and
`GET /v1/sessions/:id/artifacts`. The LIVE badge stayed on after the turn
ended. The browser gateway now serves the preset list, stores machine order
and read state in OPFS, lists session artifact descriptors, and publishes
session status to fleet subscribers. The fixture checks that the four
requests return HTTP 200 and that the LIVE badge clears. It sends browser
input to the Settings form, not to the second form on the Machines screen.
An earlier fixture could leave the app without a token and time out while
it waited for the session list. The gateway correctly refused those requests
with HTTP 401. The revised fixture waits for Settings to finish pairing
before it checks the list.

Build the Companion web client and run `node web/browser-companion.mjs`.
The fixture uses `target/companion-src/apps/vis-companion/dist-web` by
default, or the directory passed as its first argument.

On gateway `120755ff`, the fixture also passed with the public
Vis `v0.9.2` web bundle. The archive SHA-256 matched the publisher's checksum.
This check is separate from the historical client source build above.

## Relay, storage, and restart checks

The Council leader failed to publish its terminal event in 1 of 20 runs
on an earlier base. The child retirement event and the turn writer
could take the same sequence number. The browser now sends both through
one sequencer. The first fixed build passed 40 consecutive Chromium runs.

The Chromium provider fixture uses a same-origin relay with an HTTP-only
session cookie and a server-owned key for a provider on a second origin.
It checks that the relay rejects requests without a session and requests
from the wrong origin. It checks that neither the browser session cookie
nor the gateway token goes to the provider. The wrapped-key check closes
and opens the client, then checks unlock, endpoint scope, and key removal.
This fixture does not test the identity system or a production deployment.

The durable tests stop and reattach the Service Worker. They check that
view events, SDK state, turn receipts, and configured turn prices survive.
A timer pass after reattach checks times that became due while the worker
was stopped. There is no timer wake guarantee without an attached tab.
A queued turn remains durable. Unplanned worker loss interrupts a running
turn and holds its queue. An explicit drain can park plain text before the
first saved model step. The fixture checks that the same provider scope
restores that turn and releases its queue, and that a changed scope instead
interrupts it and holds its queue.

Fork-point lists, fork creation, and scoped traces work without a configured
provider. A fork copies the saved turn prefix into a new session. It copies
the latest turn attempts, iterations, and attachments with new IDs. A
running turn is copied as interrupted. The source stays unchanged. A fork
does not copy a live runtime, views, or Activity history. Iteration links
and inline attachment reads do not give the browser access to native files.

## Package sizes

| Asset | `0cf5080d` | `120755ff` |
| --- | ---: | ---: |
| Browser boot, gzip | 511,732 B | 547,912 B |
| Lazy turn WASM, gzip | 1,151,764 B | 1,203,571 B |
| macOS arm64 `vis-micro`, stable Rust | 7,642,736 B | 7,528,880 B |
| macOS arm64 `vis`, stable Rust | — | 8,825,840 B |

The boot limit is 558,357 B. Durable reads (including SDK state, search,
attachments, and forks) account for part of the boot increase. Browser
turns load separately; that asset adds pricing, restart, and receipt
handling. The gateway base also changed between runs.

The gateway `120755ff` stable build reproduced the two browser gzip sizes
and the micro executable size from `695166f2`. Its full executable is
16 B below that earlier 8,825,856 B receipt. The optional lazy route
WASM was 317,585 B gzip, and the optional OpenAPI asset was 143,593 B gzip.
These are separate downloads, not boot bytes.


## Local inference

The web `vis` package adds a dedicated inference Worker behind the same
HTTP routes as native. Web `vis-micro` does not load it. The authenticated
full boot does not fetch the inference Worker, engine or model files.

| Pinned model or route | Chrome 157 | Firefox 159 | WebKit 27.2 | Qualification |
| --- | --- | --- | --- | --- |
| Parakeet TDT 0.6B INT8 | Runs | Runs | Runs | Batch WAV use, SSE completion, exact public English transcript and word times. |
| Piper Kristin | Runs | Runs | Runs | Same pinned eSpeak data as native; nonzero 22,050 Hz inline PCM and async WAV, SSE and delete. |
| Pocket INT8 | Runs | Runs | Runs | Nonzero 24,000 Hz inline WAV from Alba and an imported clip. The clip persists across a browser restart. |
| Other Piper voices | Not run | Not run | Not run | A pack absent from the release returns model status `unavailable`. The separate pinned sample pack serves four built-in WAVs without installing a voice model. |
| Qwen3-TTS | Unavailable | Unavailable | Unavailable | The full pinned CustomVoice graph set did not load within five minutes on Chrome WebGPU. |
| VibeVoice ASR | Unavailable | Unavailable | Unavailable | The pinned ASR decoder reaches the Wasm limit on Chrome with either provider. |
| VibeVoice TTS INT8, Carter | Runs | Runs | Runs | Each full gateway test returns 28,800 PCM samples at 24 kHz with a nonzero signal. |
| Laya INT8 | ORT Wasm | ORT Wasm | ORT Wasm | `POST /v1/systemone` uses the pinned INT8 pack and shared Rust encoder. It does not use WebGPU. |
| GLiNER2.5-small FP32 | ORT Wasm | ORT Wasm | ORT Wasm | Import the pinned ZIP and activate its alias. The archive and alias persist in OPFS. |
| Other decision models | Unavailable | Unavailable | Unavailable | No qualified browser model and answer adapter. |
| Live voice (owner page) | Runs | Runs | Runs | One-use ticket, push-to-talk, Parakeet partial and final text, normal turn admission, Pocket playback and stop acknowledgement. No [remote relay](HOSTED.md#live-voice-transport). |

A missing pack, unsupported Qwen adapter or VibeVoice ASR adapter has model
status `unavailable`. See [the graph memory measurements](subsystems/inference.md#browser-graph-memory).
The VibeVoice synthesis check does not compare the WAV with a native recording.
With no Laya INT8 pack, `POST /v1/systemone` returns 409
`model-not-installed`. With the pack, the browser returns the ORT Wasm
answer unchanged. The weather fixture gives `sunny` 0.7250 on Wasm,
0.8911 on native arm64 and 0.4994 on native Linux x64 (which ranks `rainy`
first). The browser compares the complete wire shape, the label set,
identical bytes on repeated input and equality with its recorded Wasm
answer. It does not compare scores with the [native control](subsystems/inference.md#laya-int8-cpu-control).
Cold live create returns 425 `engines_not_ready`. Read and close return
404 for an unknown lease. With the models ready, a separate test supplies
a fake media stream from the pinned Parakeet WAV and observes real
AudioWorklet capture, partial and final text, and 24 kHz playback. It checks
that only final text admits a turn with a scripted loopback provider, and
that the page stops the first audio buffer before it acknowledges stop.
It checks a second turn admission, not a second playback. In a separate
run under build load, Firefox did not finish a second Pocket synthesis
within 180 seconds. A sibling window and a second use of the same ticket
both fail. The test does not use a physical microphone or an external
provider.

`web/REQUIRED-FULL` accounts for the native full sets. The fixture tests
six recorded JSON bodies per browser from two sets: four global or
session-scoped job receipts from `cover-media-local`, after it validates
and normalizes job IDs and times, and two ready model rows from
`cover-media-models`. A newly installed pack first reports `downloading`;
the test compares the native ready body after preparation. It does not
compare every HTTP exchange, header or response body in those sets.
The Laya set uses a separate ORT Wasm fixture. `cover-voice-live` uses the
owner-page behavior above, not the native WebSocket and VibeVoice ASR
sequence. Native recordings are unchanged. Both editions check the
manual sets below.

The full browser uses the same HTTP replay comparator as micro. To replay
these sets, build the `vis-golden` example `browser_replay` and run
`node web/browser-golden.mjs --full --durable --stage-provider SET ...`
with the full package. Stage the pinned GLiNER decision archive in
`VIS_TEST_DECISION_ARCHIVE` for `cover-decision-register`. These results
use the staged browser model packs and a scripted loopback provider for
populated reads. The turn and tool steps of the populated sets match. This
table is from before the current replay above.

| Full cohort | Chrome 157 | Firefox 159 | WebKit 27.2 | Remaining differences |
| --- | ---: | ---: | ---: | --- |
| `clients` | 4 / 6 | 4 / 6 | 4 / 6 | Both capabilities reads report push unavailable. |
| `health` | 6 / 7 | 6 / 7 | 6 / 7 | The capabilities read reports push unavailable. |
| `read-fresh-gateway` | 8 / 11 | 8 / 11 | 8 / 11 | Metrics differ. Capabilities and devices report push unavailable. |
| `read-populated-gateway` | 21 / 24 | 21 / 24 | 21 / 24 | The same three differences. |
| `cover-decision-register` | 2 / 2 | 2 / 2 | 2 / 2 | None. The full HTTP gate imports the pinned ZIP and creates the alias. |
| `cover-speech-voices` | 6 / 6 | 6 / 6 | 6 / 6 | None. The full HTTP gate imports, edits and deletes a real PCM clip. |
| `read-populated-media` | 33 / 35 | 33 / 35 | 33 / 35 | Staged Laya reports `installed: true` where native has no pack. Live capabilities report Parakeet and the page playback profile, not native VibeVoice ASR and its media profile. |

Both editions read the same pinned manual on demand. The package does not
fetch the manual at boot. The gateway serves the manual page, assets, search
index and not-found response. For a redirect, Fetch can follow the Worker
response but hides the original status and `Location` in manual mode.
`runtime-manual-search` matches 1 of 1 in both editions. `runtime-manuals`
matches 5 of 5: the fixture follows the redirect in Fetch and compares the
unfiltered 301 at the same Wasm gateway boundary. Both web gates check these
sets when the pinned manual is staged.

Browser metrics use the gateway's JSON and Prometheus exposition. They count
live client leases and SSE readers, retained events and sessions, and turns
that this gateway has finalized. They use the saved turn totals for tokens,
price and duration. They do not reconstruct a previous Worker's process
counters. The shared metrics route reports the
configured limit. The browser does not use a native turn coordinator. It
cannot read native VM, process or environment-cache state. It does not report
native OAuth refresh activity or process-ID-based lease reaps.

The capability and device routes keep the typed refusal because the
browser cannot deliver Web Push.

The full edition accepts an exact pinned 293,048,641-byte GLiNER ZIP only at
`POST /v1/decisions/models`. The gateway hashes chunks before it publishes
the model. It rejects a bad digest or excess bytes. Firefox can expose the
fetch body as a Blob instead of a stream; the gateway reads the Blob in
chunks and does not assemble the ZIP in Wasm memory. The test reopens the
origin, resolves the alias, runs the actual 284,689,116-byte graph and checks
that a repeated request returns the same answer. Custom archives, FP32 Laya
and training are not available in the browser.

The full fixture also verifies OPFS reuse: a new browser process and Worker
prepare Piper without a model fetch. It changes one byte of the cached
Piper configuration and restarts again. The Worker rejects a damaged
download of that same file. A retry fetches the pinned copy and recovers.
No model file is written to Git.

The full package boots at 416,792 B gzip with the replay packs. The cap
is 418,043 B. Model files, the manual and the audio client are not boot
bytes. See [the size comparison](SIZE.md#full-web-manual-metrics-and-gliner). The
optional VibeVoice TTS adapter is a separate 2,557 B gzip download. Its
model files total 1,228,078,794 B.
