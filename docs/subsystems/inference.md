# Inference

Full Vis loads local speech and decision engines.

## Native inference

Startup checks ONNX Runtime 1.30.0 and Sherpa 1.13.8 in `inference/` next to `vis` or `VIS_INFERENCE_LIB_DIR`. Missing or invalid libraries leave `Services.inference` empty and return typed unavailable replies. Startup skips models and downloads. Live voice needs the GigaAM model and Pocket models and clips.

ASR runs GigaAM Multilingual v2 (21 languages) in the Vis C engine, `crates/inference/vis-infer`, linked into `vis`. It is based on tstt by SPE Labs (MIT). Files use the full-context mode, split at pauses into parts of up to 20 s. Live voice feeds 640 ms parts to the streaming mode for the text shown while a person speaks, then decodes the whole utterance again in full-context mode for the final text (Polish FLEURS: 7.6 % to 5.1 % WER). The live start names a language (the Companion sends the device language); an unknown language falls back to detection. Files use detection.

`vis_inference::NativeInference::open` takes Vis home and the sidecar path selected by `sidecar_dir`. Batch work and installation use blocking host workers. Core stays independent of inference and files.

| Store | Default | Override |
| --- | --- | --- |
| Speech | `<vis-home>/models` | `VIS_SPEECH_MODELS_DIR` |
| Decisions | `<vis-home>/models/decisions/<id>/<revision>/<artifact>` | `VIS_DECISION_MODELS_DIR` |
| Pocket and Qwen clips | `<vis-home>/voices` | `VIS_VOICES_DIR` |

`vis-inference` pins `speech-manifest.json` and `decisions-manifest.json`. Decision loads check required files and `.vis-verified`. Opt-in Piper voices require consent. Downloads verify the pinned digest before publishing. Speech keeps one partial file per digest and resumes if the server accepts ranges. Archives report download and extraction progress. Existing model stores work offline without a global ORT install.

## Release files

`bin/stage-inference <target-triple>` writes `target/inference/<target-triple>/inference/manifest.json` and its files. Install the whole directory. Entries give relative `file`, `bytes` and `sha256`. The script checks source hashes before extraction and matches the ELF Sherpa import to staged ORT. The set includes one ORT, one Sherpa C API, notices and the Windows provider support DLL. macOS releases are arm64 only, with about 33 MB of sidecars.

## Check with real models

In a temporary home, install pinned GigaAM and Kristin Piper under `models` and place a short 16-bit PCM recording at `reference.wav`. Stage the sidecars and run:

```sh
VIS_INFERENCE_TEST=1 VIS_INFERENCE_TEST_HOME="$test_home" \
VIS_INFERENCE_LIB_DIR="$sidecar_dir" cargo test -j2 -p vis-inference offline_batch_media
```

Missing models or libraries fail the offline test. Keep the same home and sidecars for these checks.

| Pack to install | Environment | Command |
| --- | --- | --- |
| Pinned Laya INT8 | `VIS_INFERENCE_TEST_DECISION=1` | `cargo test -j2 -p vis-inference offline_laya` |
| Pinned Pocket model and voices | `VIS_INFERENCE_TEST_POCKET=1` | `cargo test -j2 -p vis-inference offline_pocket` |

## Live media

HTTP creates, reads and closes voice sessions. The origin-bound, one-use WebSocket ticket works only for its session. The worker uses 24 kHz mono PCM, bounded queues and separate input and output generations. Final transcripts use normal turn admission. The gateway requests typed JSON-line presentation records and speaks only conversation text validated in the final records.

Admission and playback events use the journal. SQLite stores admission receipts and snapshots recover them after restart. Restart drops leases, tickets and media. Stdio lacks the native media port.

Stop discards queued PCM. The host sends the ack after `NativeInference::start_live_speech` reports worker exit. The next synth waits for it. Stop has no fixed deadline. Pocket opens synthesis per segment.

Only the voice session's active turn can accept a voice task at its next iteration. New speech waits for the task input event. Prefix speech during writing and projection repair remain partial.

## Release checks

Staged bytes cover the sidecars and manifest only.

| Target | Staged bytes |
| --- | ---: |
| `aarch64-apple-darwin` | 33,196,423 |
| `aarch64-unknown-linux-gnu` | 30,106,294 |
| `x86_64-unknown-linux-gnu` | 34,467,109 |
| `x86_64-pc-windows-msvc` | 20,428,951 |

| Platform | Checks |
| --- | --- |
| macOS arm64 | Offline GigaAM, Piper, Pocket, Laya INT8, push-to-talk and TUI dictation. Missing or invalid sidecars leave local speech and decisions unavailable. |
| Linux arm64 and x64 | Sidecar load and pinned Piper and GigaAM offline in containers. |
| Windows | Staging only. DLLs and models untested on Windows. |

The macOS loopback voice check queues a second utterance, feeds it to the active turn after a tool call and speaks the reply. Restart without sidecars restores receipts and rejects the old lease and ticket. Measured stop acknowledgements took 5, 6 and 7 ms.

The pinned VibeVoice TTS check uses the Carter prompt and sample pack. A repeated seed gives the same WAV, which GigaAM transcribes.

## Model families and training

The pinned speech manifest lists exact revisions, checksums, licenses and voice terms. Sizes below are download bytes.

| Pack | Transfer bytes | License and implementation |
| --- | ---: | --- |
| GigaAM Multilingual v2 INT8 | 822,842,509 | MIT; Vis C engine, file and live ASR |
| Piper Kristin | 67,259,230 | Public-domain voice; Sherpa batch TTS. Other Piper voices carry their own terms. |
| Pocket INT8 and voice clips | 98,463,096 | CC-BY-4.0 weights; bundled clips have their own terms. Sherpa batch and live TTS. |
| VibeVoice Realtime TTS INT8 | 1,228,078,794 | MIT weights and presets, Apache-2.0 tokenizer. ORT base and speech language graphs, diffusion, and acoustic decoder. |
| Qwen CustomVoice INT4 | 3,669,476,889 | Apache-2.0. ORT talker cache, code predictor loop and codec. |
| Qwen Base INT4 and Vis Base export | 1,781,785,668 | Apache-2.0. ORT reference encoder, speaker vector, Base talker and code predictor. |

Status endpoints report readiness. Piper and Pocket count the native runtime as a ready component. Curl file sampling and tar buffering can make progress jump.

Vis runs Apache-2.0 Laya, GLiNER, Decision 2.0 and D3 with ORT. The catalog lists FP32, INT8 and training archive sizes.

Full Vis runs one offline CPU trainer at a time. Set `VIS_DECISION_TRAINING_PYTHON` to an absolute Python path with `blockether.vis_decisions` installed and `VIS_DECISION_TRAINING_DATA_ROOT` to approved inputs. Rust runs `-I -m blockether.vis_decisions._worker` with a private job specification and offline library settings. The process has no OS network jail.

Job routes read path-free status and metrics from the shared model tree. Cancel kills the worker. Restart leaves interrupted jobs stopped. Registration uses host `unzip`, verifies checksums and probes a local classifier before publishing an immutable version. Aliases stay as set.

Real training, Windows training and caller-supplied bundle uploads remain unverified.
