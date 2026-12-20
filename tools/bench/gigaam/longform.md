# Continuous speech and the 200 ms target

## Inputs and privacy

Work outside the repository on a local disk. Keep audio, references,
hypotheses, model adaptations and indexes private. Use only material
cleared for each use. Never put source names, prompt fragments or
speaker-specific corrections into the recognizer. Split by recording,
speaker and near-duplicate cluster before deriving clips. A source
directory is not a speaker ID. Reserve independent sessions for a sealed
test. Keep mixed and overlapping voices as diagnostics until reviewed.

Use the [comparison environment](compare.md), FFmpeg and the shared
library from the [FFN benchmark](ffn.md) with a matching Q8 TSTT.
Install openai-whisper 20250625 separately for the optional local
comparison. Use a trusted local checkpoint and keep its checksum.
No API credentials are needed. This is not a hosted transcription service.

```sh
umask 077
"$P" longform_prepare.py "$ROOT" "$SOURCE_A" "$SOURCE_B"
"$P" longform.py "$ROOT" native --threads 4 --model "$MODEL" --lib "$DYLIB"
"$P" longform.py "$ROOT" offline --model "$WHISPER_PT"
"$P" longform_review.py "$ROOT"/results/native-* "$ROOT"/results/offline-* "$ROOT/review"
"$P" -m unittest longform_test
```

Choose a fresh root for each configuration. Archive the exact commands,
code and library hashes locally. Results are keyed by checkpoint digest
and input SHA-256. Reruns skip complete files and replay interrupted
sessions from sample zero. For parallel runs use a fixed number of
shards with disjoint zero-based shard indices. One writer per shard.
A preview with --partial reads only completed rows common to both arms.
Check output counts against the index before interpreting results.

Keep the originals. Decode the first audio stream to mono FLAC, 16 kHz
PCM16 without gain changes, trimming or silence removal. Inspect channel
layout before downmixing future multichannel inputs. The native stream
persists across 28 s storage intervals and flushes once at EOF. Recorded
positions are sample offsets of delivery, not acoustic timestamps.
Whisper uses a 1 s context margin on both sides. Retain all raw windows
and word times. Assign a word to the half-open core containing its
midpoint. Independent alignments may shift across a seam. Review both
sides of each boundary. Never remove a repeated word by text equality.

The review queue compares normalized word sequences and includes unmatched
spans, differences at both edges, blank output and alignment flags. The
first and last words of an arbitrary interval may be partial. A disagreement
is a listening task, not a deletion count. Keep the reference null until
verified against audio. Sample agreements, silence and low-confidence
regions too. Report uncertainty or multiple readings for unclear speech.
Do not infer unseen words from context. Avoid using the same teacher
to grade its own labels. Evaluate a third independent recognizer on
disputes before spending a training run.

## Acceptance criteria

Use one model in AUTO mode, no remembered language, hard-coded strings,
decision model or routing rules. Compare native Q8, each isolated change
and the combined winner. Keep one stream and one finalization. Count
samples from capture through flush, including trailing partial frames.
Capture must precede the recording indicator. Check identical PCM hashes
on Chromium and WebKit before attributing differences to ASR.

Measure p50 and p95 from annotated speech onset to the first correct
visible prefix, first stable correct word, and from each word end to
stable display. Target 200 ms p50 for correct preview and finalization
from stop. Report the hit rate at 200 ms. For offline recognition report
end-to-end time by input length, including a 200 ms target for short
clips, plus real-time factor for long recordings. Record misses as
infinite delay. Separate audio time from wall time, queueing, render
delay and cold start. A word still in progress at 200 ms is not a
completed word. Require visible Polish improvement over paired Q8.

Measure WER, CER, insertions, substitutions, deletions, exact first and
last words, missed interior runs, repetitions and script errors separately
for every language, both offline and streaming. Audit long sessions by
duration and distance to a pause. Reject new omissions or lost edges
even if aggregate WER improves. Include PL, EN, code switching, every
supported language and speakers outside training. Report session-level
paired bootstrap intervals. Uncertain results stay experimental.
Measure peak RSS, steady resident weights, file bytes, cold load,
encoding and decoding separately on an idle host. An archive reduction
does not imply a smaller loaded model.

## Experiment order

| Hypothesis | One controlled comparison | Failure to watch |
| --- | --- | --- |
| Frame alignment delays output | Shift input 0, 10, 40, 80, 120, 159, 160, 240 and 319 ms | Dropped initial consonant |
| Transport waits unnecessarily | Paced 10, 20 and 40 ms packets at fixed encoder context | Queue growth and browser jitter |
| State reuse saves work | Warm weights and kernels, reset utterance caches each time | Cross-session leakage |
| Lookahead dominates | Train with randomized chunk lengths, evaluate 160, 320, 640 and offline | Poor later words |
| A shorter first window helps | Switch context only at an aligned cache boundary | Skipped or replayed frames |
| Flush loses tails | Sweep every remainder in a frame and an encoder window | Lost or repeated last word |
| Early exits bias speech | Compare continuous decoding to endpointing with retained pre-roll | Short turns and quiet restarts |
| Training labels limit accuracy | Reviewed references vs confidence-weighted weak labels plus clean replay | Teacher hallucinations |
| CTC helps the encoder | Joint multilingual CTC and RNN-T vs frozen readout | Fast wrong prefixes |
| Alignment training helps | FastEmit, delay penalty and constrained alignment separately | Premature guesses |
| More languages protect transfer | Balanced replay plus token and feature distillation | Dominant-language bias |
| Fewer layers save compute | Remove one block at a time, refit all surviving blocks and sequence loss | Blank collapse |
| Narrower FFNs fit cache | Structured channel removal and low-rank factorization per stack | Memory traffic increases |
| Lower precision saves RAM | Per-channel Q8, mixed precision, quantization-aware training | Boundary errors and fallback kernels |
| Repeated compute dominates | Profile cache copies, mel reuse, fused projections and thread counts | Thermal throttling |
| Decoder costs dominate | Compare greedy and bounded beam decoding on identical encoder rows | Insertions and repeated tokens |
| Display causes perceived lag | Measure receipt, revision length and first paint separately | Flicker despite good acoustic timing |

Run three training seeds. Change one variable at a time. Freeze the
candidate before opening the sealed split. No deployment from a smoke test.

## Optional Apple GPU control

Use mlx-whisper 0.4.3 with mlx and mlx-metal 0.33.0. Use the local
config.json and weights.safetensors from
[the MLX export](https://huggingface.co/mlx-community/whisper-large-v3-turbo/tree/a4aaeec0636e6fef84abdcbe3544cb2bf7e9f6fb).
Verify weights SHA-256
`951ed3fc1203e6a62467abb2144a96ce7eafca8fa77e3704fdb8635ff3e7f8a6`.
Use the metal arm instead of offline and point review at results/metal-*.
This is the same teacher family. Do not count agreement between its CPU
and GPU versions as independent evidence.

```sh
"$P" longform.py "$ROOT" metal --model "$MLX_DIR/weights.safetensors"
```

## Isolate session state

Run a fresh native offline decode per 28 s core on the same input.
Compare it with continuous native delivery and with a stream reset
at each core. A delivery event can cross the boundary. Compare total
content and listen before classifying a missing word. A flat count
from two decoders does not imply matching text.

```sh
"$P" longform.py "$ROOT" batch --model "$MODEL" --lib "$DYLIB"
```

For the local diagnostic the model used three threads and the stream
used four. Replay selected complete interior rows with the same 320 ms
packets. Read one extra packet only to ensure the end of the core is
not flushed. Check the original zero-based row index and PCM equality.

```sh
"$P" longform_reset.py "$ROOT" "$DYLIB" "$MODEL" "$NATIVE_RESULT" 0 10 12 16
```

In one exploratory session, row zero reproduced the original three
words by count. At rows 10, 12 and 16 the uninterrupted stream emitted
zero words in each core. Fresh streams emitted 7, 29 and 17 respectively.
These starts fall on whole 320 ms boundaries. Odd rows shift the
encoder grid by 160 ms and need a separate control. Rows were selected
after observing gaps. These are delivery counts, not accuracy estimates.

Next isolate predictor state, convolution and attention caches, frontend
overlap and language state independently on the same boundaries. Compare
continuous replay against a short acoustic pre-roll with the old output
suppressed by timestamps. Measure duplicated words and dropped endings
as well as blank runs. Never deploy a periodic reset from this evidence.
