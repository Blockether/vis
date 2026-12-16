# Inference

Full Vis loads local speech and decision engines.

## Native inference

Startup skips models and downloads. Live voice needs the GigaAM, FireRedVAD and Supertonic models. The gateway runs FireRedVAD on the microphone stream of a live session: it opens and ends utterances and stops playback when the user speaks over it.

ASR runs GigaAM Multilingual v2 (21 languages) in the Vis C engine, `crates/gateway/vis-inference-c`, linked into `vis`. It is based on tstt by SPE Labs (MIT). Files use the full-context mode, split at pauses into parts of up to 20 s. Live voice feeds 640 ms parts to the streaming mode for the text shown while a person speaks, then decodes the whole utterance again in full-context mode for the final text (Polish FLEURS: 7.6 % to 5.1 % WER). Companion live voice and files both detect the spoken language. Clients may name a language at live start. Unknown tags fall back to detection. Both paths clean the text of each window separately so a word repeated after a pause survives.

`vis_inference::NativeInference::open` takes Vis home. Batch work and installation use blocking host workers. Core stays independent of inference and files.

| Store | Default | Override |
| --- | --- | --- |
| Speech | `<vis-home>/models` | `VIS_SPEECH_MODELS_DIR` |
| Decisions | `<vis-home>/models/decisions/<id>/<revision>/<artifact>` | `VIS_DECISION_MODELS_DIR` |
| Imported voice clips | `<vis-home>/voices` | `VIS_VOICES_DIR` |

`vis-inference` pins `speech-manifest.json` and `decisions-manifest.json`. Decision loads check required files and `.vis-verified`. Downloads verify the pinned digest before publishing. Speech keeps one partial file per digest and resumes if the server accepts ranges. Archives report download and extraction progress. Existing model stores work offline.

## Check with real models

In a temporary home, install pinned GigaAM and Supertonic under `models` and place a short 16-bit PCM recording at `reference.wav`. Run:

```sh
VIS_INFERENCE_TEST=1 VIS_INFERENCE_TEST_HOME="$test_home" \
cargo test -j2 -p vis-inference offline_batch_media
```

Use the same home for the offline decision test. Set `VIS_D1_LIB_DIR` as described in the manual.

| Pack to install | Environment | Command |
| --- | --- | --- |
| Pinned `d1-omni-600M` Q8_0 | `VIS_INFERENCE_TEST_DECISION=1` | `cargo test -j2 -p vis-inference offline_liquid` |

To check both models with images and Omni with sound, also install `d1-3B`. Set `VIS_INFERENCE_TEST_MEDIA` to a directory with [cats.png](https://huggingface.co/datasets/huggingface/documentation-images/resolve/main/coco_sample.png) and [jfk.wav](https://github.com/ggml-org/whisper.cpp/raw/master/samples/jfk.wav).

## Live media

HTTP creates, reads and closes voice sessions. The origin-bound, one-use WebSocket ticket works only for its session. The worker uses 24 kHz mono PCM, bounded queues and separate input and output generations. Final transcripts use normal turn admission. The gateway requests typed JSON-line presentation records and speaks only conversation text validated in the final records.

Admission and playback events use the journal. SQLite stores admission receipts and snapshots recover them after restart. Restart drops leases, tickets and media. Stdio lacks the native media port.

Stop discards queued PCM. The host sends the ack after `NativeInference::start_live_speech` reports worker exit. The next synth waits for it. Stop has no fixed deadline. Supertonic speaks one sentence at a time.

Only the voice session's active turn can accept a voice task at its next iteration. New speech waits for the task input event. Prefix speech during writing and projection repair remain partial.

## Model families

The pinned speech manifest lists exact revisions, checksums, licenses and voice terms. Sizes below are download bytes.

| Pack | Transfer bytes | License and implementation |
| --- | ---: | --- |
| GigaAM Multilingual v2 INT8 | 822,842,509 | MIT; Vis C engine, file and live ASR |
| Supertonic 3 | 137,037,292 | OpenRAIL-M; use restrictions pass to users. Vis C engine, batch and live TTS, 10 preset voices, 31 languages. |
| ZONOS3-Mini | 945 MB (Q8) | Apache-2.0 weights, MIT engine (Zyphra, ggml C++ linked into `vis-inference-c`). 43 languages, 27 presets, voice cloning from a clip embedded once. |

Status endpoints report readiness. Curl file sampling and tar buffering can make progress jump.

For local decisions, `vis-inference-c` loads `libllama` and `libmtmd` on demand. One resident model serves explicit `POST /v1/systemone` requests. Switching models unloads the previous one. See [Decision models](../../resources/vis-docs/decision-models.md) for installation, limits and examples.
