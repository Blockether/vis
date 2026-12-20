# Causal CTC character pilot

Use the [language experiment](lid.md) setup, matching FLEURS transcripts
from [the opening experiment](early.md) and [the comparison environment](compare.md).
Use a new private output directory. It contains reference text, transcripts,
hidden states and trained weights. Do not distribute these files.

```sh
"$P" tools/bench/gigaam/ctc.py "$LIB" "$MODEL" "$D" "$R/en.parquet" \
    "$D/ctc" --limit 12 --epochs 40
(cd tools/bench/gigaam && "$P" -m unittest ctc_test)
```

The native TSTT probe captures every valid 1024-dimensional frame before
language fusion in AUTO mode. It feeds 330 ms initially and then 320 ms
per chunk, flushing the tail. The original RNN-T produces the reference
system output on exactly the same stream. The model stays frozen.

Train a linear projection on frame-wise layer-normalized hidden states.
Use blank ID zero and the sorted training alphabet. Optimize full-sequence
CTC with AdamW, seed 42, batch size eight and gradient norm clipping at one.
Each language contributes the first twelve eligible distinct FLEURS dev
transcripts in tar order. Skip duplicate PCM, evaluation transcripts and
sequences too short to align including blank-separated repetitions.
Do not use FLEURS dev as a quality test after training on it.

Export the projection and UTF-8 vocabulary to a head-only TSTT v4 tensor
directory. Reload it for greedy evaluation. This companion file needs
the lab reader and original GigaAM model. It is not a standalone ASR
model or a production gateway feature.

Evaluate on 21 Vis train/dev clips and 21 LibriSpeech English clips.
Neither set supplies weights, an alphabet or a checkpoint selection.
Keep Vis test sealed. Vis annotations are approximate. English onset uses
three of four 10 ms frames above 200/32768 standard deviation. Silence
and gain affect latency estimates. A matching first character alone can
count as a correct prefix. Only the stable metric requires the complete
first word to remain correct. Missing values count as infinite latency.

After language and arm, the columns are clip count, character edits,
reference characters including spaces, median first fragment delay,
matching initial prefixes, correct prefixes by 500 ms after onset, empty
outputs, median stable correct first word delay and premature fragments.
All delays are audio-clock milliseconds. Head time measures PyTorch
projection and argmax over cached chunks, excluding encoding and UI.

## Local pilot

The 35-character head used 148,238 bytes. Mean training loss fell from
4.196 to 0.222. The integrated rerun reproduced the TSTT bytes and quality counts.
Median projection time varied from 0.47 to 1.77 ms per clip on an M4
Max under competing workloads.

| Corpus | Arm | Character edits | First ms | Prefix correct | By 500 ms | Stable ms |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| PL | Native | 153/604 | 1250 | 15/21 | 0/21 | 1540 |
| PL | CTC | 320/604 | 1030 | 16/21 | 1/21 | ∞ |
| EN | Native | 20/999 | 750 | 19/21 | 2/21 | 760 |
| EN | CTC | 366/999 | 750 | 11/21 | 2/21 | ∞ |

No missing or premature fragments. Fewer than half the CTC outputs had
the correct stable first word in either language. Reject rollout. This
tiny pilot tests the pipeline. Evaluate larger, speaker-diverse training
sets and independent validation before selecting an operating point.
