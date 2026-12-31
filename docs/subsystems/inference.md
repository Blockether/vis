# Inference

Full Vis loads local speech and decision engines.

## Native inference

Startup skips models and downloads. When a microphone opens, a thread of its own reads the parts of the GigaAM file that are not in memory, unless the system is short of memory. Live voice needs the GigaAM and FireRedVAD models. Pokka or a provider engine adds spoken answers. The gateway runs FireRedVAD on the microphone stream of a live session: it opens and ends utterances and stops playback when the user speaks over it.

ASR runs GigaAM Multilingual v2 (21 languages) in the Vis C engine, `crates/gateway/vis-inference-c`, linked into `vis`. It is based on tstt by SPE Labs (MIT). Files use the full-context mode, split at pauses into parts of up to 20 s. A computer with at least 6 fast cores reads two or three parts beside each other. The final text of live voice does not wait for them. Live voice feeds 640 ms parts to the streaming mode for the text shown while a person speaks, then decodes the whole utterance again in full-context mode for the final text (Polish FLEURS: 7.6 % to 5.1 % WER). Clients may name a language at live start. Otherwise dictation, voice sessions and uploads into a session start from the languages that people speak to this Vis: the one of the session, then the usual one of all sessions. The store counts only sure readings. The surest reading wins. Detection runs when the known languages read badly, and always for a speaker whose only known language does not use Latin letters. If at most a tenth of the counts belongs to such languages, a short or weak reading with Cyrillic letters loses, unless it clearly is one of them. A named language that the model does not know is detected. The final text of dictation, voice and uploads into a session prefers common software words (`words.c`); live text, the CLI and the mobile library do not. The gateway cleans each window separately so a word repeated after a pause survives.

`vis_inference::NativeInference::open` takes Vis home. Batch work and installation use blocking host workers. Core stays independent of inference and files.

| Store | Default | Override |
| --- | --- | --- |
| Speech | `<vis-home>/models` | `VIS_SPEECH_MODELS_DIR` |
| Decisions | `<vis-home>/models/decisions/<id>/<revision>/<artifact>` | `VIS_DECISION_MODELS_DIR` |

`vis-inference` pins `speech-manifest.json` and `decisions-manifest.json`. Decision loads check required files and `.vis-verified`. Downloads verify the pinned digest before publishing. Speech keeps one partial file per digest and resumes if the server accepts ranges. Archives report download and extraction progress. Existing model stores work offline.

## Offline transcription with vis-transcribe

```sh
vis-transcribe transcribe --models-dir "$models" --language pl --mode verbatim --input mic.wav --input system.wav
```

Use `--language pl` for a Polish conversation. The selected language applies to every input, including short replies and retries. Omit the option or pass `--language auto` for automatic detection. An unsupported code returns `unsupported_language` with the list of accepted codes before the CLI loads the models.

The CLI defaults to `--mode verbatim`. It keeps the words the recognizer returns after boundary repair. It cannot restore sounds the detector or recognizer missed. Use `--mode clean` to apply spelling corrections and remove fillers in each window. The mode applies to all inputs. Both modes build segments from the resulting words. The gateway uses `clean` for files and live speech.

Clean mode removes `uh`, `umm` and `uhh` in all languages. Polish also removes `hm`, `hmm`, `yyy`, `eee` and `ymm`. English also removes `um` and `erm`. An explicit language takes precedence. In automatic mode, the filter applies language rules only when fastText scores the window text at least 0.90 for that language.

The CLI loads the models once and reads each 16 kHz WAV in input order. It writes one JSON event per line to stdout. After the `progress` events, a single `result` contains two arrays, `segments` and `words`. Both use `input_index` starting at zero, `text`, `start_ms` and `end_ms`. Silence produces no entries and keeps its input index. If any input fails, the CLI emits an `error` and exits with a nonzero status without returning a partial transcript.

GigaAM reports a `confidence` score between 0 and 1 for each word. The default `--confidence-method geometric` uses the geometric mean of the token scores. Use `--confidence-method arithmetic` for the arithmetic mean. Both methods count each token once per word if it contributes a letter or digit. The CLI omits the score when no token qualifies or when a correction replaces or merges words. Changes to capitalization keep the score. Scores are uncalibrated.

Times are relative to the start of each file. To assemble a conversation, add each track's start offset to both times on every word. Sort by adjusted start time, keep the original word order on ties, then group words by speaker and pause. Overlapping words on separate tracks can both be valid.

## Mobile transcription

Expo and React Native apps use [`@blockether/vis-speech`](../../packages/vis-speech/README.md). It wraps the library below and downloads the models.

[`vis-inference-ffi`](../../crates/gateway/vis-inference-ffi/README.md) exposes offline transcription and live [dictation](../../crates/gateway/vis-inference/src/dictation.rs) to Swift and Kotlin. The host supplies the pinned files and a worker thread. The adapter verifies the files and calls the same [Transcriber](../../crates/gateway/vis-inference/src/transcriber.rs) as the CLI. Both callers share the [options and result format](../../crates/gateway/vis-inference/src/transcription.rs). A cancellation request stops the next audio read.

The package builds the existing Rust dependencies, including gateway types. No gateway runs on the phone. [`vis-inference-c/build.rs`](../../crates/gateway/vis-inference-c/build.rs) selects speech decoders by target OS. It omits Cohere and TDT on iOS and Android. Desktop builds keep their default engines. The package script links only the native objects needed by the C API.

## Check with real models

In a temporary home, install pinned GigaAM and Pokka under `models` and place a short 16-bit PCM recording at `reference.wav`. Run:

```sh
VIS_INFERENCE_TEST=1 VIS_INFERENCE_TEST_HOME="$test_home" \
cargo test -j2 -p vis-inference offline_batch_media
```

Use the same `VIS_INFERENCE_TEST_HOME` for the offline decision test. Set `VIS_D3_LIB_DIR` as described in the manual.

| Pack to install | Environment | Command |
| --- | --- | --- |
| Pinned `d3-edge` Q8_0 | `VIS_INFERENCE_TEST_DECISION=1` | `cargo test --locked -j2 -p vis-inference offline_edge` |

## Live media

HTTP creates, reads and closes voice sessions. The origin-bound, one-use WebSocket ticket works only for its session. The worker uses 24 kHz mono PCM, bounded queues and separate input and output generations. Final transcripts use normal turn admission. The gateway requests typed JSON-line presentation records and speaks only conversation text validated in the final records.

Admission and playback events use the event hub. SQLite stores admission receipts and snapshots recover them after restart. Restart drops leases, tickets and media. Stdio lacks the native media port.

Stop discards queued PCM. The host sends the ack after `NativeInference::start_live_speech` reports worker exit. The next synth waits for it. Stop has no fixed deadline. The first sentence of Pokka goes out in pieces while the engine computes it; later sentences are computed beside each other and go out in order. Up to four readings share one model and the fast cores, and more wait in line. Live recognition goes before speech.

Speech follows the language of the text. `vis_inference` reads the main language of the whole text and changes the voice only for a sentence of at least 20 letters in another language, so a term or a name keeps the voice. A text without evidence keeps the language of the last one. `tempo.rs` makes speech 10% faster and keeps its pitch.

Only the voice session's active turn can accept a voice task at its next iteration. New speech waits for the task input event. Prefix speech during writing and projection repair remain partial.

## Model families

The pinned speech manifest lists exact revisions, checksums, licenses and voice terms. Sizes below are download bytes.

| Pack | Transfer bytes | License and implementation |
| --- | ---: | --- |
| GigaAM Multilingual v2 INT8 | 822,842,509 | MIT; Vis C engine, file and live ASR |
| Pokka 1.0 Q8 | 455 MB | Apache-2.0 weights as a `.tstt` file for the C engine in `vis-inference-c`; `crates/gateway/vis-inference-c/tools/convert_pokka.py` makes it. `pokka-core` (Rust) only turns text into tokens. 24 languages, 38 voices (CC0, CC-BY-4.0, Apache-2.0). Vis removed the Mimi voice encoder, so the pack cannot clone a voice. Japanese is off: it needs a reader that Vis does not ship. |

Status endpoints report readiness. Curl file sampling and tar buffering can make progress jump.

For local decisions, `vis-inference-c` loads `libllama` on demand. One model is resident at a time. D3 Edge accepts text and JSON, plus images with the optional projector. Liquid D1 also accepts images, and Omni accepts WAV. Send requests to `POST /v1/systemone`. See [Decision models](../../resources/vis-docs/decision-models.md) for installation, limits and examples.
