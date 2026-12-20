# Narrow Q8 student

This Apple Silicon pilot uses the existing TSTT v4 loader. GigaAM stores
one integer FFN multiplier per stack. Reduce it from four to three in the
last stack, removing 1,024 of 4,096 hidden channels from each of twelve
FFNs across six layers. Earlier stacks stay unchanged. The resulting
file saves 25,264,128 bytes (3.07%). Resident memory was not measured.

Follow the [lab setup](README.md) and [profile build](profile.md). Use
the optional English sample and PyArrow from [the comparison](compare.md).
Run from the lab directory. Set LIB_DIR and MODEL to absolute paths.
Use trusted models and a stable copy of the native archives.

```sh
D="$HOME/.cache/vis-giga-lab"
P="$D/env/bin/python"
"$P" -m unittest distill_test
VECLIB_MAXIMUM_THREADS=2 "$P" distill.py "$LIB_DIR" "$MODEL" "$D/clips.jsonl" \
  --english "$R/en.parquet"
```

The temporary C probe records hidden activations and residual contributions
from the native Q8 teacher with automatic language selection and 320 ms
chunks on the training split only. Each FFN takes up to 512 evenly spaced
rows and ranks channels by activation energy times squared output weight
norm. Both students keep the same input rows, biases and output columns.
The distilled student additionally fits the missing contribution with
dual ridge regression on retained features. Regularization is 5% of the mean
Gram diagonal. Both students requantize the output matrix per row.
The fit uses teacher inputs throughout, so errors can accumulate at replay.
This is layer-wise reconstruction, without sequence loss or student fine-tuning.

Replay each temporary student with capture disabled. The English control
takes the first five short LibriSpeech examples and does not affect training.
The original test split remains sealed. Each row prints corpus, model, bytes,
context in ms, total edits, correct starts, median first text in ms and
median feed time per clip in ms. Polish times subtract the annotated onset.
English times begin at sample zero. Single-pass feed times on a shared host
cannot establish a speed change.

## Pilot results

Sixteen training clips, five Polish development clips (20 reference words)
and five English controls (65 words). Cells give word edits and correct
first words out of five. The last column is the same across all models.

| Corpus | Chunk ms | Teacher | Pruned | Distilled | Median first text ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| Polish | 160 | 8 / 4 | 11 / 3 | 7 / 5 | 960 |
| Polish | 320 | 7 / 3 | 10 / 4 | 9 / 4 | 1000 |
| English | 160 | 5 / 4 | 6 / 4 | 5 / 4 | 1290 |
| English | 320 | 5 / 4 | 5 / 5 | 5 / 5 | 1290 |

Distillation recovered some pruning losses, but the Polish 320 ms arm
still added two edits over the teacher. Reject rollout. Validate on new
sessions with longer bilingual calibration before retrying.
