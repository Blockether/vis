# Native GigaAM and external streaming controls

The deployment format stays TSTT. Run the existing GigaAM Q8 model via
the native C API. Use ONNX Runtime only to evaluate the external
[Nemotron 3.5 streaming model](https://huggingface.co/nvidia/nemotron-3.5-asr-streaming-0.6b).
The measurements apply to the Soniqo exports and this greedy harness.
They do not establish parity with the original NeMo checkpoint.

## Replay

Follow the [lab setup](README.md) and [native library build](ffn.md).
Use a private working directory. Install the optional comparison packages
in the lab virtual environment. Download these snapshots with their
matching encoder, decoder, joint, external data, languages and vocabulary.

- [FP16](https://huggingface.co/soniqo/Nemotron-3.5-ASR-Streaming-Multilingual-0.6B-ONNX-FP16/tree/76daabfd0aaf5ec6ef1e6640eae3b364af6c9970)
- [INT8](https://huggingface.co/soniqo/Nemotron-3.5-ASR-Streaming-Multilingual-0.6B-ONNX-INT8/tree/1ce4daedd303e01d4e603634a72c28562f1a6855)
- [LibriSpeech sample](https://huggingface.co/datasets/hf-internal-testing/librispeech_asr_dummy/tree/5be91486e11a2d616f4ec5db8d3fd248585ac07a/clean)
  saved as en.parquet

Run from the repository root with the paths from the native build.

```sh
uv pip install --python "$P" librosa==1.0.1 onnxruntime==1.32.0 pyarrow==26.0.1
for export_dir in "$R/fp" "$R/int8"; do
  "$P" tools/bench/gigaam/compare_stream.py "$D/clips.jsonl" "$R/en.parquet" \
    "$R/lib.dylib" "$R/q8.tstt" "$export_dir"
done
```

Use Polish train/dev clips with approximate human labels and the first
equal number of English clips under 100,000 samples. Concatenate the
first ten pairs with 150 ms silence and alternate language order. This
tests a switch between speakers, with no reset. These cuts do not
represent spontaneous code switching. Use automatic prompts and a
separate known-language control. Never infer the language from labels in
the automatic arm.

Both use 320 ms chunks and four CPU threads. Vis gets 10 ms packets.
Nemotron uses 5120-sample blocks, periodic Hann, reflect padding and
a zero-padded tail, following the [Soniqo streaming frontend](https://github.com/soniqo/speech-swift/tree/main/Sources/NemotronStreamingASR).
Carry the attention, convolution, mel and predictor state. Remove locale
tags and punctuation for scoring. Preserve repetitions.

Columns are corpus, prompt, engine, clip count, word edits, reference
words, correct starts, median first fragment ms, clips with Cyrillic,
empty transcripts, matching initial prefixes and median real-time factor.
Only Polish times subtract labeled speech onset. English and mixed times
start at sample zero. The race simulates the earliest preview on the
audio clock with Vis winning ties and producing the final stream text.
Its prefix score belongs to the preview. It ignores scheduling and the
cost of running two models. No audio leaves the machine.

## Local pilot on M4 Max

Quality is the number of word edits / reference words, followed by
correct first words / clips. Measure the flushed stream, before gateway
cleanup. The Polish set is short and approximate. English uses a different
speaker and material. Do not rank languages by these numbers. Use only
paired comparisons within each row.

| Corpus and prompt | Vis Q8 | Nemotron FP16 | Nemotron INT8 |
| --- | --- | --- | --- |
| Polish auto | 43/112, 14/21 | 73/112, 7/21 | 75/112, 7/21 |
| Polish specified | 25/112, 21/21 | 60/112, 10/21 | 56/112, 13/21 |
| English auto | 8/192, 19/21 | 15/192, 20/21 | 16/192, 19/21 |
| English specified | 6/192, 20/21 | 13/192, 20/21 | 15/192, 19/21 |
| Mixed auto | 64/182, 8/10 | 68/182, 5/10 | 71/182, 5/10 |

With automatic Polish input the median first fragment came at 1250 ms
for Vis, 1010 for FP16 and 1040 for INT8. Both external runs missed three
clips entirely. Counting misses as infinite, the simulated race reached
960 ms with either external model. Correct first prefixes fell from
15/21 to 11/21 with FP16 and 12/21 with INT8. Keep the native path.
The English automatic first fragment medians were 1290/1280/1280 ms
from sample zero. No reliable CPU ranking across these backends under
concurrent host load.

The lines starting with `split` replay the two halves independently using
the exact cut and report Polish engine, English engine, prompt and total
edits. This is an oracle boundary experiment. Across 182 mixed words,
separate Vis streams gave 31 errors with auto and 14 with known prompts.
Selecting Vis for Polish and Nemotron FP16 for English gave 36 and 21.
Using INT8 for English gave 37 and 23. Test natural speaker boundaries
and short pauses next. Never cut the live stream on a fixed silence duration
based on these artificial joins.
