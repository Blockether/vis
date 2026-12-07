# Inference

## Native inference

The full build opens ONNX Runtime 1.30.0 and Sherpa 1.13.8 from the `inference` directory next to `vis`. `VIS_INFERENCE_LIB_DIR` can name a different directory. Startup checks both version strings. It does not load a model or download any file. If either library is absent or invalid, the gateway leaves `Services.inference` empty and uses the existing typed replies. Live voice also needs the installed VibeVoice ASR and Pocket models and clips.

`vis_inference_native::NativeInference::open` makes the port for a specified Vis home and sidecar directory. `sidecar_dir` selects the release directory. Batch and installation work use blocking workers; core and browser crates do not gain filesystem access or an inference dependency.

The speech and decision manifests are pinned in `vis-inference-catalog`. The speech store reads `<vis-home>/models` or `VIS_SPEECH_MODELS_DIR`; `VIS_PARAKEET_MODEL_DIR` can override the Parakeet directory. The decision store reads `<vis-home>/models/decisions/<id>/<revision>/<artifact>` or `VIS_DECISION_MODELS_DIR`, checks required files, and uses the existing `.vis-verified` marker. Imported Pocket and Qwen clips use `<vis-home>/voices` or `VIS_VOICES_DIR`. A named Piper voice with opt-in terms is not installed without explicit consent. Downloads check the pinned archive or file checksum before publication.
Speech downloads keep a partial file for each pinned digest. A retry uses
the saved offset if the server accepts ranges. An archive reports download
and extraction progress. The runtime can use an existing model store without
downloading; it does not install an application-wide copy of ORT.

## Release files

Run `bin/stage-inference <target-triple>`. It writes `target/inference/<target-triple>/inference/manifest.json` and the files it lists. Each `file` is relative to that directory, with `bytes` and `sha256` for the staged bytes. Copy the full directory. The staged set has one ONNX Runtime and one Sherpa C API, plus notices and the Windows provider support DLL. The stage script checks source hashes before extraction; ELF preparation matches the pinned Sherpa import to the one staged ONNX Runtime. macOS x64 has no pinned ORT 1.30.0 artifact yet. Sherpa publishes an x64
archive. The checked ORT 1.30.0 PyPI wheels, npm bundle and NuGet bundle
provide arm64 but not x64 for macOS. Intel Mac releases ship `vis-micro`
only, with zero inference-sidecar bytes. The arm64 sidecars are about 33 MB;
there is no verified Intel size. Building ORT from source would add a new
compiler and dependency supply chain to release CI. An older Intel ORT could
reject the pinned API or different graph operators. Do not offer Intel `vis`
until a pinned sidecar passes the loader and real model checks.

## Check with real models

Use a temporary home. Install the pinned Parakeet and Kristin Piper packs into its `models` directory, and place a short 16-bit PCM speech recording at `reference.wav`. Stage the sidecars and run:

```sh
VIS_INFERENCE_TEST=1 VIS_INFERENCE_TEST_HOME="$test_home" \
VIS_INFERENCE_LIB_DIR="$sidecar_dir" cargo test -j2 -p vis-inference-native offline_batch_media
```

This test is offline. It fails if the model files or libraries are absent. For a second offline check, install the pinned Laya INT8 bundle there and set `VIS_INFERENCE_TEST_DECISION=1`. Run `cargo test -j2 -p vis-inference-native offline_laya` with the same test home and library directory.

To check Pocket synthesis on the same host, install the pinned Pocket model and voice packs, set `VIS_INFERENCE_TEST_POCKET=1`, and run `cargo test -j2 -p vis-inference-native offline_pocket` with the same home and library directory.

For the public HTTP and WebSocket checks, use an external model cache:

```sh
tools/e2e/voice.py --sidecars "$sidecar_dir" --cache "$model_cache"
tools/e2e/voice.py --sidecars "$sidecar_dir" --cache "$model_cache" --offline --live
```

The first command checks Parakeet, Piper, short WAV audio, long synthesis jobs,
and the reply when the sidecars are absent. The second also checks VibeVoice
batch and live transcription, a partial before the utterance ends, the one-use
media ticket, turn admission, Pocket PCM, playback receipts and native stop
acknowledgement. It also checks import, editing, synthesis and removal
of a reference voice. It uses a provider fixture on loopback. Missing
cache files or an unreachable download produce skip status 77, not a pass.
Add `--decisions` to check the pinned Laya INT8 pack through `/v1/systemone`.
Add `--qwen-tts` to check the pinned Qwen speaker and clone bundles. The test
checks that the same seed gives the same speaker WAV and that Parakeet can
transcribe the speaker and the clone. The test writes to a temporary home only.
Use `--tui /path/to/vis-tui` on macOS to also check dictation in the
TUI. The test denies microphone access and gives the recorder a fixture WAV.

## Live media

HTTP creates, reads and closes the voice session. An origin-bound, one-use
WebSocket ticket opens the media connection for that session only. The worker
uses 24 kHz mono PCM, bounded queues and separate input and output generations.
A final transcript uses the normal turn admission path. The full gateway
requests typed JSON-line presentation records, checks the final records and
speaks only validated conversation text. Admission and playback events use the session journal. Admission receipts also
use the shared SQLite aggregate. A snapshot can recover those receipts after
a restart. It does not restore a lease, a ticket, or media. `vis-micro`, stdio and the browser build do not get the
native media port.

A stop request discards queued PCM. The host sends the acknowledgement after
`NativeInference::start_live_speech` reports that the native worker returned.
The next synth waits for that acknowledgement. The host does not guarantee a
stop time. Pocket opens its synth again for each segment.

Only an active turn owned by the voice session can receive a new voice task at
its next iteration. The host accepts new speech from that turn after the task
input event confirms consumption. Prefix speech while the model is writing,
and projection repair are not complete.

## Release checks

The sidecar sizes include the staged file manifest, but not the executable or downloaded models.

| Target | Staged bytes |
| --- | ---: |
| `aarch64-apple-darwin` | 33,196,423 |
| `aarch64-unknown-linux-gnu` | 30,106,294 |
| `x86_64-unknown-linux-gnu` | 34,467,109 |
| `x86_64-pc-windows-msvc` | 20,428,951 |

The macOS arm64 release passed offline batch speech, Laya INT8, a complete
push-to-talk turn and Pocket playback. The TUI passed dictation
with a test recording. An absent or invalid sidecar left speech and local
decisions unavailable without stopping the gateway. Both Linux sidecars
loaded in isolated containers in the base checks. The Linux arm64 and x64
pairs also ran pinned Piper and Parakeet in local containers with no network.
Windows staging passed, but the DLLs and models did not run on Windows.

On macOS arm64, `vis-micro` stayed at 7,192,192 bytes from the base
`93cfc27` to this change. `vis` is 8,289,072 bytes without the sidecars.
The browser boot stayed at 1,486,677 bytes raw, 542,753 bytes gzip and
434,543 bytes Brotli. The boot, lazy route and browser turn WASM hashes
match the base.

On gateway `120755ff`, `read-fresh-media` matches all
22 exchanges in both editions. It is in the micro `REQUIRED` list.
`read-populated-media` matches 32 of 35 in both editions: two `tasks_seq`
values and the second client registration count differ. In the full edition
with staged sidecars, `read-fresh-gateway` matches 10 of 11. `/v1/capabilities`
matches. `/metrics` differs on the recorded heap maximum. The micro edition
matches 9 of 11; it does not advertise local engines it cannot run.

The macOS arm64 offline checks on `120755ff` ran real Parakeet, Piper,
Pocket and Laya. The public TUI accepted dictation from the audio fixture.
Missing or corrupt sidecars left local speech unavailable. These checks do
not repeat the live voice or non-Laya decision cases below.

For the voice follow-up on `8b10c22`, `vis-micro` stayed at 7,542,352 bytes
and the browser boot stayed at 1,383,490 raw, 511,477 gzip and 410,889 Brotli
bytes. The boot, lazy route and browser turn WASM hashes match the base.
The full executable is
8,656,096 bytes. The offline macOS arm64 test passed with pinned models, and
one measured stop acknowledgement arrived in 7 ms. This is not a stop bound.
On the `cd1174d6` rebase, `vis-micro` stayed at 7,492,720 bytes and browser
boot stayed at 511,533 gzip bytes. The full executable is 8,623,104 bytes.
The full check and the public macOS arm64 batch speech check passed there.

The macOS arm64 voice check held a loopback provider during a turn. A second
utterance entered its queue. After the tool call, the running turn received
that input and spoke the reply. A restart without sidecars returned the same
receipts and refused the old lease and ticket. The stop acknowledgement in
this run arrived in 5 ms. This is not a stop bound.

The VibeVoice TTS check used the pinned graphs and the Carter prompt. Two
requests with the same seed returned the same WAV. Parakeet transcribed the
WAV. The check also read the pinned sample pack.

## Model families and training

These are download sizes, not executable or memory sizes. The exact revisions,
checksums, licenses and voice terms are in the pinned speech manifest.

| Pack | Transfer bytes | License and implementation |
| --- | ---: | --- |
| Parakeet TDT INT8 | 487,170,055 | CC-BY-4.0; Sherpa batch ASR |
| Piper Kristin | 67,259,230 | Public-domain voice; Sherpa batch TTS. Other Piper voices carry their own terms. |
| Pocket INT8 and voice clips | 98,463,096 | CC-BY-4.0 weights; bundled clips have their own terms. Sherpa batch and live TTS. |
| VibeVoice Streaming ASR INT8 | 2,742,379,518 | MIT weights; ORT batch and live ASR |
| VibeVoice Realtime TTS INT8 | 1,228,078,794 | MIT weights and presets, Apache-2.0 tokenizer. ORT base and speech language graphs, diffusion, and acoustic decoder. |
| Qwen CustomVoice INT4 | 3,669,476,889 | Apache-2.0. ORT talker cache, code predictor loop and codec. |
| Qwen Base INT4 and Vis Base export | 1,781,785,668 | Apache-2.0. ORT reference encoder, speaker vector, Base talker and code predictor. |

Model preparation reports readiness through the status endpoints. The native runtime counts as a ready component for Piper and Pocket.
Curl file-growth sampling and tar buffering can expose uneven intermediate
percentages.

The pinned decision models declare Apache-2.0. Vis runs Laya, GLiNER,
Decision 2.0 and D3 with ORT. The catalog lists the FP32, INT8 and training
archive sizes. To replay the three pinned
non-Laya choice responses, install `gliner2.5-small` (FP32 and INT8),
`decision2.0-kai-0.6b` (INT8), and `d3-edge` (FP32) with
`vis decisions models download --model <id> --precision <precision>` and run:

```sh
python3 tools/e2e/decision.py --binary target/debug/vis \
  --sidecars target/inference/aarch64-apple-darwin/inference \
  --models "$VIS_DECISION_MODELS_DIR"
```

This test uses real graphs and recorded choice results. It does not cover every
model, precision, or question type.

The full gateway can start one offline CPU trainer at a time. Set
`VIS_DECISION_TRAINING_PYTHON` to an absolute path to Python with
`blockether.vis_decisions` installed. Set `VIS_DECISION_TRAINING_DATA_ROOT` to
the directory with the approved input files. Rust invokes `-I -m
blockether.vis_decisions._worker` with a private job specification and offline
library settings. These settings are not an OS network jail. Job routes read
path-free status and metrics from the shared decision model tree. Cancelling
terminates the worker. After restart, an interrupted job does not resume.

Registration uses `unzip` from the host, validates checksums and runs a local
classifier probe before it publishes an immutable version. It does not change
an alias. The E2E uses a stand-in worker that returns an existing FP32 bundle;
it checks staging, progress, cancellation, registration and restart, not
actual training. Windows training and upload of caller-supplied bundles are
not verified in this slice.


## Shared inference check

On macOS arm64 with the stable standard library, the change from `86cd160a`
to `ac4454b8` measured:

| Asset | Base bytes | New bytes |
| --- | ---: | ---: |
| Native `vis-micro` | 7,909,872 | 7,909,856 |
| Native `vis` without sidecars | 9,190,304 | 9,206,992 |
| Browser micro boot, raw | 1,227,024 | 1,227,024 |
| Browser micro boot, gzip | 453,579 | 453,579 |
| Browser micro boot, Brotli | 368,137 | 368,137 |

There is no full browser boot to measure. The probe assets below are separate.

The 10 staged native media and decision recordings have the same report
on both builds: 95 exchanges match and 1 differs. The existing difference
is the missing `capabilities.enabled` field on live voice creation. The
recorded local decision matches on native. The offline native live voice
fixture separately passes capture, playback, stop and restart with the
staged worker and models. One stop acknowledgement took 6 ms. This is not
a stop bound.

## Browser engine probe

This probe is not part of either gateway boot. It loads the official
`onnxruntime-web` 1.30.0 package in a dedicated Worker. The npm integrity
and the SHA-256 and length of each engine file are in
[`web/onnxruntime.lock.json`](../../web/onnxruntime.lock.json). Do not copy the
package or model files into Git.

| Engine profile | Raw bytes | Gzip bytes | Result |
| --- | ---: | ---: | --- |
| ORT Wasm, one thread | 14,314,404 | 3,677,976 | Both probe graphs run in all three browsers. |
| ORT WebGPU with its Wasm support files | 26,901,320 | 6,616,651 | Both graphs run when an adapter is available. The probe does not count GPU kernels. |
| Pure Rust (`tract-onnx` 0.23.11) | 7,526,894 | 1,979,002 | Chromium loaded the WASM. The exact Piper graph failed at `Cast`, with an unresolved `range` symbol. No WAV or RTF. |

ORT sizes sum its three engine assets. Tract includes its Wasm and JS loader.
Gzip uses level 9 on each file. These assets do not enter the micro boot budget.
Full web uses ORT Wasm. It can select WebGPU when the browser has an adapter
and falls back to the CPU provider if a graph cannot start on WebGPU. The
WebGPU bundle is larger and was slower on these short inputs. Firefox had
no adapter in this fixture. Tract is not used: it did not pass the pinned
Piper graph. Other Tract browser or model combinations and Candle were not tested.

| Browser on macOS arm64 | Provider | Laya INT8 load / run (ms) | Piper Kristin load / run (ms) | Piper RTF |
| --- | --- | ---: | ---: | ---: |
| Chrome 157.0.8103.80 | Wasm | 1,270 / 231 | 939 / 101 | 0.17 |
| Chrome 157.0.8103.80 | WebGPU | 2,016 / 503 | 1,662 / 392 | 0.68 |
| Firefox 159.0 | Wasm | 1,691 / 191 | 1,358 / 91 | 0.17 |
| Firefox 159.0 | WebGPU | No adapter | No adapter | — |
| WebKit 27.2 | Wasm | 1,123 / 229 | 759 / 106 | 0.17 |
| WebKit 27.2 | WebGPU | 1,856 / 1,422 | 1,871 / 361 | 0.55 |

One run per cell, rounded to the nearest millisecond. Load includes Worker
engine and model fetches over loopback and session creation. It does not
include download from the public model source or archive extraction. The
first graph call can compile kernels and is not a steady-state measurement.
Piper RTF is run time divided by the duration of a short generated clip.
The browser decoded the 22,050 Hz mono PCM WAV in each passing Piper case.
Piper used fixed phoneme IDs, not the native eSpeak frontend. The Laya
runs in the table used a synthetic token row and checked both heads for
finite values. These graph checks do not prove route behavior.

The shared Laya tokenizer and answer code also ran the real weather
question from `tools/e2e/voice.py`. Each browser returned the native choice
`sunny`, 21 input tokens and action probability 1. None matched the native
`sunny` probability of `0.8911` or passed the fixture's `> 0.8` check.

| Browser | Provider | Load / run (ms) | `sunny` probability | Exact replay |
| --- | --- | ---: | ---: | --- |
| Chrome | Wasm | 1,375 / 455 | 0.7250 | Fail |
| Chrome | WebGPU | 3,163 / 1,154 | 0.7403 | Fail |
| Firefox | Wasm | 2,179 / 548 | 0.7250 | Fail |
| WebKit | Wasm | 1,564 / 545 | 0.7250 | Fail |
| WebKit | WebGPU | 2,879 / 791 | 0.7403 | Fail |

The real-question run includes tokenizer preparation and answer handling.
Changing graph optimization to disabled, basic or extended on Chrome Wasm
did not change its result. The synthetic-row pass does not show an exact replay.

### Laya INT8 CPU control

The fixture prepares one question with the shared Rust tokenizer. The probe
sent the same five buffers (little endian) to ORT Web and the native CPU
control. A native arm64 build of `Encoder::prepare` independently returned
exactly the same token IDs, marker positions and question type as Wasm.
Native controls used NumPy to pack the row with the same dimensions, integer
widths and masks as `DecisionSession::laya`.

| Input | Type | Shape | SHA-256 |
| --- | --- | --- | --- |
| `input_ids` | `int64` | `[1,21]` | `d667c0ba59b8ace6c770799b36186a812fc74b46d53f7b846aeee2ce5c1338be` |
| `attention_mask` | `int64` | `[1,21]` | `7b0f2fad20a85cf0019788e98b3bf0246e7c45861e5741368767c361c16c2392` |
| `marker_pos` | `int64` | `[1,2]` | `3be236ded2769d2ed742ea347ca9a80db37d11e00414a1b898e84d7b04d25300` |
| `marker_mask` | `bool` | `[1,2]` | `9dcf97a184f32623d11a73124ceb99a5709b083721e878a16d78f596718ba7b2` |
| `qtype` | `int64` | `[1]` | `af5570f5a1810b7af78caf4bc70a660f0df51e42baf91d4de5b2328de0e83dfc` |

All rows used ORT 1.30.0 and the same pinned graph and sidecar. Native used
only `CPUExecutionProvider`, with an intra-op thread count of four, on a
Mac arm64 host and a Linux x64 container limited to one CPU. ORT Web used
one Wasm thread. The native ORT profiles show two quantized paths:
124 `DynamicQuantizeMatMul` nodes with optimizations on; 124
`DynamicQuantizeLinear` and 124 `MatMulInteger` with optimizations off.

| Runtime | Optimization | Choice logits (sunny, rainy) | `sunny` | Rank |
| --- | --- | --- | ---: | --- |
| Native arm64 CPU | All | `1.768327, -2.239349` | 0.8911 | sunny, rainy |
| Native arm64 CPU | Disabled | `0.966179, -1.151696` | 0.7523 | sunny, rainy |
| Native x64 CPU | All and disabled | `0.421124, 0.425344` | 0.4994 | rainy, sunny |
| ORT Web Wasm CPU | All and disabled | `1.161532, -0.686766` | 0.7250 | sunny, rainy |

The differences are present at the graph output, with byte-equal inputs
and with graph optimization off. The pinned INT8 CPU paths do not give the
same result on all platforms. The measured Wasm absolute probability
change is 0.1661 against the arm64 native golden, or 0.0273 against the
unoptimized arm64 control. These are differences after the model
uses its `choice:2` temperature (1.90635633) and rounds the returned scores
to four decimal places. They are measurements on one question, not
cross-model tolerances. The native golden stays exact. The browser
returns the ORT Wasm answer unchanged. Its replay checks the complete
wire shape and label set, identical response bytes on repeated input, and
exact equality with `web/fixtures/laya-ort-wasm.json`, not the arm64 scores.
Decision inference uses Wasm even when a WebGPU adapter is available.

The native catalog pins the Laya INT8 archive at 366,311,961 bytes. Its
ONNX graph and external data are 2,310,937 and 421,791,744 bytes. The native
Piper Kristin archive is 67,259,230 bytes. Its ONNX graph is 63,531,507
bytes. These are the only two models in this probe. Parakeet, Pocket,
VibeVoice ASR and TTS, all Qwen variants, the other Piper voices, Laya FP32,
GLiNER, Decision 2.0 and D3 did not run in this probe. See the catalog for their pinned sizes.

To repeat the probe, stage the official npm package's `dist` directory and
one public archive from `crates/inference/vis-inference-catalog/` in temporary storage.
The script verifies the engine files and the native pin before it opens the
archive. It starts an isolated loopback fixture and a new browser profile.

```sh
node web/inference-probe.mjs "$ORT_DIST" "$LAYA_INT8_ZIP" wasm laya
node web/inference-probe.mjs "$ORT_DIST" "$PIPER_KRISTIN_ARCHIVE" wasm piper opfs
```

To measure Tract without adding it to a gateway build:

```sh
CARGO_TARGET_DIR="$PWD/target" cargo build --locked -j2 --release \
    --manifest-path web/probes/tract/Cargo.toml --target wasm32-unknown-unknown
wasm-bindgen --target web --out-dir "$TRACT_DIST" \
    target/wasm32-unknown-unknown/release/vis_tract_probe.wasm
mv "$TRACT_DIST/vis_tract_probe.js" "$TRACT_DIST/vis_tract_probe.mjs"
node web/inference-probe.mjs "$TRACT_DIST" "$PIPER_KRISTIN_ARCHIVE" tract piper
```

Use `wasm-bindgen` 0.2.130. The probe passes the same fixed Piper phonemes
and scales to each runtime. Tract evaluates the graph after it opens the
model; its run failed before it could return PCM.

Build the optional Rust tokenizer probe to run the real weather question.
Its separate Wasm module and JS loader are 1,783,652 B raw and 641,238 B
with level-9 gzip. The micro package does not include them. The command
exits 1 if the reply differs from `cover-decision-local`.

```sh
VIS_RELEASE_STD=stable VIS_BUILD_JOBS=2 bin/build --release \
    --target wasm32-unknown-unknown -p vis-inference-laya \
    --features browser-probe --example browser_laya
wasm-bindgen --target web --out-dir "$LAYA_DIST" \
    target/wasm32-unknown-unknown/release/examples/browser_laya.wasm
mv "$LAYA_DIST/browser_laya.js" "$LAYA_DIST/browser_laya.mjs"
VIS_BROWSER_LAYA_PROBE="$LAYA_DIST" \
    node web/inference-probe.mjs "$ORT_DIST" "$LAYA_INT8_ZIP" wasm laya
```

`bin/web-test-inference --probe` runs both engine fixture checks. Set
`VIS_PIPER_KRISTIN_ARCHIVE`, `VIS_LAYA_INT8_ZIP`, `VIS_ORT_WEB_DIST` and
`VIS_BROWSER_LAYA_PROBE` to the staged inputs. It exits 77 when the model
archives are absent and 1 on a wrong result. It checks the Laya reply
against `cover-decision-local`. This is an engine check, not a full browser
gateway gate.

Use `webgpu` to request that execution provider. For Firefox or WebKit, set
`VIS_BROWSER` and `VIS_PLAYWRIGHT` as for the browser golden fixture. `opfs`
measures a verified cache in the fixture origin. A new Chromium Worker reused
Piper bytes without another fetch. After one stored byte changed, it rejected
the entry and fetched the verified graph again. This cache test uses hashes
derived from the verified archive on the fixture server; it does not install
browser model downloads or change the gateway store.

## Browser graph memory

On Chrome 157 on macOS arm64, the ORT Web 1.30.0 session-creation probe
checked the size and SHA-256 of every staged graph. It reported the largest
observed Wasm memory, not browser RSS, the download buffer, GPU memory, or
peak memory during synthesis. A Wasm32 heap cannot exceed 4 GiB.

| Pack | Provider | Largest Wasm memory | Result |
| --- | --- | ---: | --- |
| VibeVoice ASR 1.5B INT8 | Wasm | 4,294,901,760 B | Encoder loaded; decoder failed with `std::bad_alloc`. |
| VibeVoice ASR 1.5B INT8 | WebGPU | 4,294,901,760 B | Encoder loaded; decoder failed with `std::bad_alloc`. |
| VibeVoice TTS 0.5B INT8 | Wasm | 2,120,744,960 B | All four graphs loaded. |
| VibeVoice TTS 0.5B INT8 | WebGPU | 1,701,117,952 B | All four graphs loaded. Synthesis was not tested on WebGPU. |
| Qwen CustomVoice 1.7B INT4 | Wasm | 4,138,401,792 B | First five graphs loaded. The audio decoder could not allocate another 457,908,449 B. |
| Qwen CustomVoice 1.7B INT4 | WebGPU | Not measured | The six-graph run did not return the first session within five minutes. |
| Qwen CustomVoice audio decoder alone | WebGPU | 1,169,096,704 B | The 457,908,449 B graph loaded in 1.04 s. This does not qualify the full pack. |

On the WebGPU retry, the VibeVoice ASR 948,513,775 B encoder loaded in
1.77 s with 2,312,962,048 B of Wasm memory. The 1,782,442,259 B decoder
reached the Wasm limit. The Qwen run began with the 1,278,241,408 B text
embedding graph. It reported no completed graph or memory reading before
the test stopped. Neither result qualifies a speech adapter.

Use `node web/browser-graph-probe.mjs <cache> <pack-id> wasm` after
packaging the full site. The cache uses digest file names. Use `webgpu`
for the second provider. This checks only graph loading. The Qwen Base
packs and memory limits on other browser engines were not tested.

## Full browser speech

Build `bin/web-package --full` to write the web `vis` files under
`target/web-full`. `bin/web-package` still writes web `vis-micro` under
`target/web`. Use separate origins for the two editions. They register a
Service Worker at the same scope.

Set `VIS_WEB_MODEL_ARCHIVES` to the native golden downloads directory, with
file names equal to the archive SHA-256. The packer checks each archive's
size and SHA-256 against the [native manifest](../../crates/inference/vis-inference-catalog/speech-manifest.json)
before it reads the required files. It writes a per-file manifest and
same-origin content-addressed assets. A missing pack is unavailable, not
installed. The browser does not accept a model URL or a digest from an API
request. A new model or voice requires a new pinned release manifest.

The inference Worker checks cached and downloaded bytes before ORT gets
access to them. It keeps checked copies under `vis-inference-v1` in OPFS.
It opens a model session again after the page closes. State and batch job
results live in the page-owned Worker: reconnect to a new page and prepare
again to verify the cached files. Job deletion cancels queued work or stops
between graph calls. It does not abort an active ORT call. Do not share an
origin or profile across browser accounts that cannot share model storage.

The packer verifies the pinned ORT Web 1.30.0 and eSpeak NG 1.0.2 npm
assets. The bundle includes both license texts. Use `VIS_ORT_WEB_DIST` and `VIS_ESPEAK_WEB_PACKAGE` to supply the
unpacked directories for an offline build. In browsers with an adapter,
ORT tries WebGPU and retries session creation with Wasm if it fails.
The Wasm provider uses one thread. The web Piper frontend uses the same
pinned `espeak-ng-data` and voice configuration as native. The published
[eSpeak NG Wasm package](https://github.com/ianmarmour/espeak-ng.js) is
GPL-3.0-or-later. The bundle includes its license. Review source distribution
requirements before public hosting.

Set `VIS_WEB_MODEL_FILES` to a directory of individually pinned VibeVoice
TTS files, named by SHA-256. The packer checks and stages the complete set.
The browser uses ORT Wasm for synthesis. Select `vibevoice-local` and prepare
the model before posting text; the default voice is `carter`. The Worker
uses the pinned speaker prompts with the shared Rust tokenizer. It returns
24 kHz mono WAV. VibeVoice samples and WebGPU synthesis are not qualified.
The model endpoint returns a typed `unavailable` state with the measured
reason for the pinned ASR and Qwen models. The Qwen WebGPU result is not
a memory measurement.

The Pocket and Qwen voice routes share reference clips in OPFS. Import a
16-bit mono or stereo WAV with `POST /v1/speech/voices?engine=pocket-tts-local&name=Your%20Clip`.
The clip needs at least one second of audio. The store keeps at most 30 seconds
of mono audio and its label, language and text. List, edit, sample and delete
these clips on the same origin. Set `voice_id` to the clip ID when you prepare
Pocket, and use that ID as `voice` in the speech request. Pocket resamples up
to the first ten seconds of the clip to 24 kHz for the encoder. Qwen can
manage the same clips but cannot synthesize from them.

The full package stages the pinned Laya INT8 archive from the same directory.
Use `"model": "laya-typed-decisions"` and `"precision": "int8"` on
`POST /v1/systemone`. Listing the model does not start the Worker. Without
the staged archive the model still reports `installed: false` and inference
returns `model-not-installed`. Explicit Laya FP32 is not available. The
Worker loads a separate Rust tokenizer and answer module on the first
decision. It verifies ONNX and external data with the speech OPFS installer.

To use GLiNER2.5-small FP32, send the pinned ZIP to `POST /v1/decisions/models`
with `Content-Type: application/zip` and its `X-Content-SHA256`. The full
browser accepts only the digest in the pinned decision catalog. The gateway
checks it while it writes chunks to OPFS, validates a real ORT Wasm answer,
then returns the content address. Set an alias with
`PUT /v1/decisions/aliases/:name` and use the alias in `/v1/systemone`.
The archive is not part of the static release. The other decision models
and training remain unavailable.

Run `bin/web-test-inference` for the real worker and gateway routes. It
exits 77 before packaging if required model archives or the Parakeet example
WAV are absent. By default it uses `target/cover-assets`. Supply the pinned
example path in `VIS_WEB_PARAKEET_WAV` if it is staged elsewhere. Set
`VIS_TEST_DECISION_ARCHIVE` to the pinned GLiNER ZIP for the full check, or
run `bin/golden stage-models decision-register` if you use the default cache.
Set
`VIS_WEB_INFERENCE_TEST_MODEL=vibevoice` with `VIS_WEB_MODEL_FILES` to test
the optional VibeVoice synthesis pack. See
[BROWSER-COMPAT.md](../BROWSER-COMPAT.md#local-inference) for test results and
what remains unavailable. Do not use the probe as a substitute for this check.

### Browser live voice

Start the full package with a durable store and a provider profile. Prepare
`parakeet-local` on `/v1/voice/model` and `pocket-tts-local` with `voice_id=alba`
on `/v1/speech/model`. Poll the model routes until both are `ready`. Then the
owner page can `POST /v1/sessions/:sid/voice/live` with a version 1 English,
`local_speech` request. The route returns 425 `engines_not_ready` until the
models are ready. `GET` and `DELETE` on `.../live/:vid` read and close the lease.

From a user action, call `connectVoice(lease, { onEvent })` from
`/voice-page.js`. It requests a microphone with `getUserMedia`. If permission
takes longer than the 15-second ticket, close that lease and create another.
Call `startUtterance()` and `finishUtterance()` for push-to-talk, `stopSpeech()`
to interrupt audio, and `close()` to release the port and microphone. Use the
`stream` and `context` options to supply a media stream and audio context
instead. The page stops the supplied tracks when it closes the lease.

The AudioWorklet sends bounded 24 kHz mono PCM frames. Parakeet emits partial
transcripts from 4-, 8- and 16-second prefixes of a capture. It transcribes the
complete capture for the final; it does not use a VibeVoice streaming decoder.
Only nonempty final text enters the normal turn queue. Audio and partial
transcripts stay on the page and its Workers. The configured provider gets
the final text as part of the ordinary turn request.

The page plays up to 400 characters of saved final prose through Pocket Alba.
It drops audio from an old output epoch and acknowledges stop after it stops
its current audio node. Stop does not cancel the text turn or abort an
active ORT call. A new voice reply can supersede an older pending reply. If
the media port stops answering, the page stops its tracks when the lease
expires. The browser does not stream voice segments, detect silence
automatically, act on spoken commands, or keep a live lease or its receipts
across worker loss.
The admitted turn is saved in OPFS. Remote WebSocket media is
[unavailable](../HOSTED.md#live-voice-transport).
