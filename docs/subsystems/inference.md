# Inference

Full Vis loads local speech and decision engines.

## Native inference

Startup checks ONNX Runtime 1.30.0 in `inference/` next to `vis` or `VIS_INFERENCE_LIB_DIR`. Missing or invalid libraries leave `Services.inference` empty and return typed unavailable replies. Startup skips models and downloads. Live voice needs the GigaAM, FireRedVAD and Supertonic models. The gateway runs FireRedVAD on the microphone stream of a live session: it opens and ends utterances and stops playback when the user speaks over it.

ASR runs GigaAM Multilingual v2 (21 languages) in the Vis C engine, `crates/gateway/vis-inference-c`, linked into `vis`. It is based on tstt by SPE Labs (MIT). Files use the full-context mode, split at pauses into parts of up to 20 s. Live voice feeds 640 ms parts to the streaming mode for the text shown while a person speaks, then decodes the whole utterance again in full-context mode for the final text (Polish FLEURS: 7.6 % to 5.1 % WER). Companion live voice and files both detect the spoken language. Clients may name a language at live start. Unknown tags fall back to detection. Both paths clean the text of each window separately so a word repeated after a pause survives.

`vis_inference::NativeInference::open` takes Vis home and the sidecar path selected by `sidecar_dir`. Batch work and installation use blocking host workers. Core stays independent of inference and files.

| Store | Default | Override |
| --- | --- | --- |
| Speech | `<vis-home>/models` | `VIS_SPEECH_MODELS_DIR` |
| Decisions | `<vis-home>/models/decisions/<id>/<revision>/<artifact>` | `VIS_DECISION_MODELS_DIR` |
| Imported voice clips | `<vis-home>/voices` | `VIS_VOICES_DIR` |

`vis-inference` pins `speech-manifest.json` and `decisions-manifest.json`. Decision loads check required files and `.vis-verified`. Downloads verify the pinned digest before publishing. Speech keeps one partial file per digest and resumes if the server accepts ranges. Archives report download and extraction progress. Existing model stores work offline without a global ORT install.

## Release files

`bin/stage-inference <target-triple>` writes `target/inference/<target-triple>/inference/manifest.json` and its files. Install the whole directory. Entries give relative `file`, `bytes` and `sha256`. The script checks source hashes before extraction. The set includes one ORT, its notices and the Windows provider support DLL. macOS releases are arm64 only.

## Check with real models

In a temporary home, install pinned GigaAM and Supertonic under `models` and place a short 16-bit PCM recording at `reference.wav`. Stage the sidecars and run:

```sh
VIS_INFERENCE_TEST=1 VIS_INFERENCE_TEST_HOME="$test_home" \
VIS_INFERENCE_LIB_DIR="$sidecar_dir" cargo test -j2 -p vis-inference offline_batch_media
```

Missing models or libraries fail the offline test. Keep the same home and sidecars for these checks.

| Pack to install | Environment | Command |
| --- | --- | --- |
| Pinned Laya INT8 | `VIS_INFERENCE_TEST_DECISION=1` | `cargo test -j2 -p vis-inference offline_laya` |

## Live media

HTTP creates, reads and closes voice sessions. The origin-bound, one-use WebSocket ticket works only for its session. The worker uses 24 kHz mono PCM, bounded queues and separate input and output generations. Final transcripts use normal turn admission. The gateway requests typed JSON-line presentation records and speaks only conversation text validated in the final records.

Admission and playback events use the journal. SQLite stores admission receipts and snapshots recover them after restart. Restart drops leases, tickets and media. Stdio lacks the native media port.

Stop discards queued PCM. The host sends the ack after `NativeInference::start_live_speech` reports worker exit. The next synth waits for it. Stop has no fixed deadline. Supertonic speaks one sentence at a time.

Only the voice session's active turn can accept a voice task at its next iteration. New speech waits for the task input event. Prefix speech during writing and projection repair remain partial.

## Release checks

Staged bytes cover the sidecars and manifest only.

| Target | Staged bytes |
| --- | ---: |
| `aarch64-apple-darwin` | 29,011,914 |
| `aarch64-unknown-linux-gnu` | 25,481,588 |
| `x86_64-unknown-linux-gnu` | 29,331,243 |
| `x86_64-pc-windows-msvc` | 16,830,719 |
| `aarch64-pc-windows-msvc` | 17,096,448 |

| Platform | Checks |
| --- | --- |
| macOS arm64 | Offline GigaAM, Supertonic, Laya INT8, push-to-talk and TUI dictation. Missing or invalid sidecars leave local speech and decisions unavailable. |
| Linux arm64 and x64 | Sidecar load and pinned Supertonic and GigaAM offline in containers. |
| Windows | Staging only. DLLs and models untested on Windows. |

The macOS loopback voice check queues a second utterance, feeds it to the active turn after a tool call and speaks the reply. Restart without sidecars restores receipts and rejects the old lease and ticket. Measured stop acknowledgements took 5, 6 and 7 ms.


## Model families and training

The pinned speech manifest lists exact revisions, checksums, licenses and voice terms. Sizes below are download bytes.

| Pack | Transfer bytes | License and implementation |
| --- | ---: | --- |
| GigaAM Multilingual v2 INT8 | 822,842,509 | MIT; Vis C engine, file and live ASR |
| Supertonic 3 | 137,037,292 | OpenRAIL-M; use restrictions pass to users. Vis C engine, batch and live TTS, 10 preset voices, 31 languages. |
| ZONOS3-Mini | 945 MB (Q8) | Apache-2.0 weights, MIT engine (Zyphra, ggml C++ linked into `vis-inference-c`). 43 languages, 27 presets, voice cloning from a clip embedded once. |

Status endpoints report readiness. Curl file sampling and tar buffering can make progress jump.

Vis runs Apache-2.0 Laya, GLiNER, Decision 2.0 and D3 with ORT. The catalog lists FP32, INT8 and training archive sizes.

Full Vis runs one offline CPU trainer at a time. Set `VIS_DECISION_TRAINING_PYTHON` to an absolute Python path with `blockether.vis_decisions` installed and `VIS_DECISION_TRAINING_DATA_ROOT` to approved inputs. Rust runs `-I -m blockether.vis_decisions._worker` with a private job specification and offline library settings. The process has no OS network jail.

Job routes read path-free status and metrics from the shared model tree. Cancel kills the worker. Restart leaves interrupted jobs stopped. Registration uses host `unzip`, verifies checksums and probes a local classifier before publishing an immutable version. Aliases stay as set.

Real training, Windows training and caller-supplied bundle uploads remain unverified.
