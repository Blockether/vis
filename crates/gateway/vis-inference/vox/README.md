# Local Vox synthesis

The gateway keeps one Metal process per inference worker. Batch and live
speech take turns. The gateway unloads it on idle expiry, memory pressure,
cancellation, sink closure or a protocol error. A new request starts a new
process if needed. No text or audio is replayed after a failure.

## Build on Apple silicon

From this directory, run `./build /absolute/path/to/vox-stream` with the
Apple SDK. The build embeds the Metal source. The program uses Metal and
Accelerate. It runs natively without MLX.

Set `VIS_VOX_EXECUTABLE` to that absolute path or place `vox-stream`
beside the gateway. Select `vox-local` for synthesis. To set the default
for live requests, use `VIS_SPEECH_SYNTHESIS_ENGINE=vox-local`.

Keep the following trusted local assets beside the executable.

- `VOX2.tstt` and `VOX2.header` hold the supported Q4 model and its exact
  tensor directory. The kernel layout is fixed and checked before use.
- `bpe.bin` holds the exported tokenizer.
- `gosia.f` and `darkman.f` each hold 39 voice patches of 4 by 64
  little-endian floats. Use only voices cleared for the intended use.
- Optional `gosia.pl.txt` and `darkman.pl.txt` hold the matching single-line
  UTF-8 transcripts for Polish speech.

Deploy the gateway and runner together. Set `voice` to `darkman` (default)
or `gosia` on each batch or live request. Switching speakers resets the
language model prefix. Each voice keeps its own reference features and
initial decoder state. Both share the model weights.
Restart the worker after replacing files on disk.

Both voices default to Polish. An explicit batch language takes precedence.
Polish mode uses the transcript and audio to condition synthesis.
If the transcript is absent or leaves too few tokens for the text,
the model uses the voice alone.

## Polish speech

Polish requests expand valid day-first dates with matching dots, slashes or
hyphens, and ISO dates. Years must be between 1000 and 2999. Dates use the
genitive, as in “Spotkanie odbędzie się drugiego sierpnia”. Spell out the
date for other grammatical contexts. Amounts take a trailing zł, PLN, EUR,
€, USD or % and up to two decimal digits. Long requests fall back to the
original text if expansion exceeds the tokenizer budget.

The streaming filter reduces upper-band energy during voiced speech.
It leaves strong fricatives mostly unchanged. Each request starts with a
fresh envelope and overlap buffer. Rebuild the runner to apply these changes.

## Checks

Set `VIS_INFERENCE_TEST_VOX=1`, `VIS_INFERENCE_TEST_HOME` to a test home,
and the two engine variables above. Run
`cargo test -p vis-inference --lib offline_vox` from the workspace.
The tests cover batch WAV, live frames, process reuse, request isolation,
early sink closure, recovery and idle eviction.
