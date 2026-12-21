# Offline Parakeet control

Use the [native multilingual setup](poly.md) and [PL/EN pilot data](corpus.md).
Use [the comparison Python](compare.md) with sherpa-onnx 2.0.4. Set PARA to
the local sherpa-onnx-nemo-parakeet-tdt-0.6b-v3-int8 directory. It must
contain encoder, decoder and joiner INT8 ONNX files and tokens.txt.
Use matching TSTT weights for both native builds.

```sh
"$P" -m unittest parakeet_public_test
"$P" parakeet_public.py "$D" "$MODEL" "$BASE" "$UPDATED" "$PARA" --count 3 --controls
```

All arms decode the same complete mono float32 clips at 16 kHz. No
language hints, prompts, rewrites or hotwords. Parakeet uses the exported
NeMo transducer via the CPU provider with 128 features and greedy decoding.
Both native builds use AUTO. Each arm requests four threads.

Take three distinct short FLEURS prompts per language in archive order
as in gap_bench.py. The optional controls use Vis train/dev only and
the matched short LibriSpeech subset. Vis labels are approximate.
Exclude mixed examples and sealed tests. Normalize FLEURS with lab.words and the optional controls with
compare_stream.words to match each source reference.
Columns after each group name give clips, reference words and the count
of unequal raw native strings. Each arm reports word edits, deletions,
correct starts, correct endings, empty hypotheses, median decode ms and
median real-time factor. Break edit ties by fewer deletions.

This single pass on a busy host includes first-use compute, excludes
model load and uses fixed arm order. It cannot establish production
latency, streaming onset or long-session behavior. Tiny language groups
are diagnostic only. This benchmark does not change model routing.

## Local offline results

Both native libraries returned identical raw text on all 18 FLEURS
clips. The table shows word edits. There were no empty hypotheses.

| FLEURS | Words | Native before | Native after | Parakeet |
| --- | ---: | ---: | ---: | ---: |
| PL | 42 | 0 | 0 | 1 |
| EN | 46 | 8 | 8 | 5 |
| DE | 37 | 3 | 3 | 2 |
| FR | 71 | 3 | 3 | 12 |
| ES | 29 | 2 | 2 | 2 |
| RU | 34 | 2 | 2 | 3 |
| Total | 259 | 18 | 18 | 25 |

The two native builds each had one deletion, 17 correct starts and
15 correct endings. Parakeet had three deletions, 18 correct starts
and 15 correct endings. The French subset alone accounts for a larger
difference than the pooled gap. Do not rank the models by this sample.

## Optional controls

The two native libraries also returned identical raw text on each
control. Use the same apostrophe and markup handling as the existing
comparison benchmark. The Vis references contain neither apostrophes
nor markup. Never use these control scores as held-out model selection.

| Control | Arm | Edits | Deletions | Correct starts | Correct ends | Empty |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Vis PL | Native, both | 45/112 | 19 | 13/21 | 12/21 | 2 |
| Vis PL | Parakeet | 30/112 | 4 | 17/21 | 14/21 | 0 |
| LibriSpeech EN | Native, both | 4/192 | 0 | 20/21 | 20/21 | 0 |
| LibriSpeech EN | Parakeet | 6/192 | 0 | 20/21 | 19/21 | 0 |
