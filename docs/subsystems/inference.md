# Inference

## Native inference

The full build opens ONNX Runtime 1.30.0 and Sherpa 1.13.8 from the `inference` directory next to `vis`. `VIS_INFERENCE_LIB_DIR` can name a different directory. Startup checks both version strings. It does not load a model or download any file. If either library is absent or invalid, the gateway leaves `Services.inference` empty and uses the existing typed replies. Live voice also needs the installed VibeVoice ASR and Pocket models and clips.

`vis_inference_native::NativeInference::open` makes the port for a specified Vis home and sidecar directory. `sidecar_dir` selects the release directory. Batch and installation work use blocking workers; core crates do not gain filesystem access or an inference dependency.

The speech and decision manifests are pinned in `vis-inference-native` (`speech-manifest.json`, `decisions-manifest.json`). The speech store reads `<vis-home>/models` or `VIS_SPEECH_MODELS_DIR`; `VIS_PARAKEET_MODEL_DIR` can override the Parakeet directory. The decision store reads `<vis-home>/models/decisions/<id>/<revision>/<artifact>` or `VIS_DECISION_MODELS_DIR`, checks required files, and uses the existing `.vis-verified` marker. Imported Pocket and Qwen clips use `<vis-home>/voices` or `VIS_VOICES_DIR`. A named Piper voice with opt-in terms is not installed without explicit consent. Downloads check the pinned archive or file checksum before publication.
Speech downloads keep a partial file for each pinned digest. A retry uses
the saved offset if the server accepts ranges. An archive reports download
and extraction progress. The runtime can use an existing model store without
downloading; it does not install an application-wide copy of ORT.

## Release files

Run `bin/stage-inference <target-triple>`. It writes `target/inference/<target-triple>/inference/manifest.json` and the files it lists. Each `file` is relative to that directory, with `bytes` and `sha256` for the staged bytes. Copy the full directory. The staged set has one ONNX Runtime and one Sherpa C API, plus notices and the Windows provider support DLL. The stage script checks source hashes before extraction; ELF preparation matches the pinned Sherpa import to the one staged ONNX Runtime. Vis has no Intel Mac release. The arm64 sidecars are about 33 MB.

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
a restart. It does not restore a lease, a ticket, or media. `vis-micro` and stdio do not get the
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

On gateway `120755ff`, `read-fresh-media` matches all
22 exchanges in both editions. The micro HTTP replay ran it.
`read-populated-media` matches 32 of 35 in both editions: two `tasks_seq`
values and the second client registration count differ. In the full edition
with staged sidecars, `read-fresh-gateway` matches 10 of 11. `/v1/capabilities`
matches. `/metrics` differs on the recorded heap maximum. The micro edition
matches 9 of 11; it does not advertise local engines it cannot run.

The macOS arm64 offline checks on `120755ff` ran real Parakeet, Piper,
Pocket and Laya. The public TUI accepted dictation from the audio fixture.
Missing or corrupt sidecars left local speech unavailable. These checks do
not repeat the live voice or non-Laya decision cases below.

For the voice follow-up on `8b10c22`, `vis-micro` stayed at 7,542,352 bytes.
The full executable is
8,656,096 bytes. The offline macOS arm64 test passed with pinned models, and
one measured stop acknowledgement arrived in 7 ms. This is not a stop bound.
On the `cd1174d6` rebase, `vis-micro` stayed at 7,492,720 bytes. The full executable is 8,623,104 bytes.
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

The 10 staged native media and decision recordings have the same report
on both builds: 95 exchanges match and 1 differs. The existing difference
is the missing `capabilities.enabled` field on live voice creation. The
recorded local decision matches on native. The offline native live voice
fixture separately passes capture, playback, stop and restart with the
staged worker and models. One stop acknowledgement took 6 ms. This is not
a stop bound.
