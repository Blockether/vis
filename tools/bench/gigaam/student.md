# Depth-reduced GigaAM student

Use the [native archive](profile.md), [lab](README.md) and
[English Parquet sample](compare.md). Use a trusted GigaAM Multilingual
v2 Q8 snapshot. From tools/bench/gigaam on Apple Silicon run

```sh
"$P" -m unittest student_test
VECLIB_MAXIMUM_THREADS=2 "$P" student.py "$LIB_DIR" "$MODEL" "$D/clips.jsonl" "$R/en.parquet"
```

The experiment fits on 16 Vis training clips, evaluates the five Vis
development cuts and takes five English controls in dataset order.
Exclude the sealed test split. Both student files are temporary and
require about 1.1 GB of disk together. The native stream receives 10 ms
packets with automatic language selection. No gateway session state is read.

Keep 5/7/4 blocks in the original 7/12/6 stacks. Preserve endpoints and
selected interior blocks, retaining their original residual coefficients.
Renumber surviving tensors and drop the associated FiLM projections
of removed layers. The choice is a fixed heuristic. Counting source
checkpoint tensor elements except preprocessing and rotary tables gives
about 496M retained elements after removing the nine blocks, two FiLM
projections and nine residual coefficients. Packed TSTT size includes
folded tensors, scales and the decoder tables.

Collect the full model's output of each stack's final projection and the
pruned model's input to that same projection on aligned 320 ms streams.
Fit all three output matrices independently by dual ridge regression
toward their original weights. Use at most 1024 evenly spaced valid rows
per stack. Requantize per output row and reload the resulting TSTT in
the native engine. The student uses the same dimensions and output
vocabulary as the teacher. This is a one-pass feature fit. It does not
train the full network on sequence loss or compensate downstream for
previous projection changes during fitting.

Rows print context, corpus, model, word edits, correct first words, lost
previously correct starts, median first fragment on the audio timeline
in ms and median summed feed time per clip in ms. Polish subtracts the
annotated onset. English starts at sample zero. Run time on a shared
machine is for diagnostics only. A quick incorrect fragment and an
empty transcript can both hide severe quality loss. Count deletions.

## Local pilot

The 822,841,448-byte teacher gave 1,233 / 619 / 1,233 valid frames
at the three stacks. Both 542,784,488-byte students loaded natively.
Each cell gives edits and correct starts out of five. Polish references
have 20 words, English 65.

| Chunk ms | Corpus | Teacher | Pruned | Projection fit |
| --- | --- | --- | --- | --- |
| 320 | PL | 7 / 3 | 20 / 0 | 20 / 0 |
| 320 | EN | 5 / 4 | 65 / 0 | 65 / 0 |
| 160 | PL | 8 / 4 | 20 / 0 | 20 / 0 |
| 160 | EN | 5 / 4 | 65 / 0 | 65 / 0 |

Reject both students. Every evaluation group had a missing median first
fragment for both students. Counting these as speedups would reward
blank output. The teacher's PL medians were 1,000 ms at 320 and 960 ms
at 160. Its English median was 1,290 ms at both settings. The projection
fit alone could not restore emission after nine layers were removed.
Test shallower cuts and sequence-level supervision before scaling up.

A control export retaining all original layers reproduced the original
TSTT byte for byte.
